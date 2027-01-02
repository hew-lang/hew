// Serve only static assets through Playwright. All compilation happens in the page.
import { browserAssets, chromium, host } from "./assets.mjs";
import { readFileSync } from "node:fs";
import { Worker } from "node:worker_threads";
import { runInWorker } from "../../hew-wasm-host/src/index.js";
const [runtimePath, manifest, pattern] = process.argv.slice(2);
const limited = new Set(
  readFileSync(new URL("test/browser-stack-limited.txt", host), "utf8").split(
    /\r?\n/,
  ),
);
let nodeMatches = 0;
let nodeRuntime;

// Give the same bytes the stack allowance of the stock Node host. Report
// finite recursion separately from the browser executions that matched.
async function checkNode(c, bytes) {
  const runtime = (nodeRuntime ??= await WebAssembly.compile(
    readFileSync(runtimePath),
  ));
  const program = await WebAssembly.compile(Uint8Array.from(bytes));
  const worker = new Worker(new URL("src/worker.js", host), {
    resourceLimits: { stackSizeMb: 256 },
  });
  try {
    const output = [],
      errors = [];
    const { result } = runInWorker(
      worker,
      {
        runtime,
        program,
        env: c.env,
        args: c.args,
        timeLimitMs: c.timeLimitMs,
      },
      { stdout: (b) => output.push(b), stderr: (b) => errors.push(b) },
    );
    const r = await result;
    return (
      r.status === "exited" &&
      !r.error &&
      r.exitCode === c.exit &&
      Buffer.concat(output).toString() === c.stdout &&
      (c.stderr == null || Buffer.concat(errors).toString() === c.stderr)
    );
  } finally {
    await worker.terminate();
  }
}
const acceptance = (name) =>
  readFileSync(
    new URL(`../../../tests/core-acceptance/cases/${name}.hew`, import.meta.url),
    "utf8",
  );
const source = readFileSync(new URL("milestone.hew", import.meta.url), "utf8");
const cases = manifest
  ? JSON.parse(readFileSync(manifest)).filter(
      (c) => !pattern || new RegExp(pattern).test(c.id),
    )
  : [
      ...["first", "warm", "warm2"].map((id) => ({
        id,
        source,
        exit: 0,
        stdout: "ANSWER:\n123\n4.5\n",
      })),
      {
        id: "deep-calls",
        source: readFileSync(
          new URL("deep-calls.hew", import.meta.url),
          "utf8",
        ),
        stdout: "defer 1\nclosed 1\n-1\ndefer 2\nclosed 2\n-1\n",
        stderr: "",
        exit: 0,
      },
      {
        id: "http-deep-calls",
        source: readFileSync(
          new URL("http-deep-calls.hew", import.meta.url),
          "utf8",
        ),
        stdout:
          "200\n100\nwalker cleanup ran\nwalker overflowed\n100\nmain cleanup ran\n",
        stderr:
          "hew: failure: StackOverflow (215) at playground.hew:6:1\n" +
          "hew:   in actor Walker#1 handler Walker.unbounded\n" +
          "hew:   supervised as Group#2/walker\n" +
          "hew: failure: StackOverflow (215) at playground.hew:6:1\n",
        exit: 1,
      },
      {
        id: "overflow-cleanup",
        source: acceptance("stack-overflow-unsupervised-root"),
        stdout: "descending\nmain cleanup ran\n",
        stderr: "hew: failure: StackOverflow (215) at playground.hew:3:1\n",
        exit: 1,
      },
      {
        // Exercise the crash hook and restart even on a worker whose
        // stack cannot reach the separate 10,000-call floor.
        id: "overflow-restart",
        source: acceptance("stack-overflow-supervised-restart").replaceAll(
          "10000",
          "100",
        ),
        stdout:
          "100\n100\nunbounded cleanup ran\nwalker overflowed\n0\n100\n100\nprocess continued\n",
        stderr:
          "hew: failure: StackOverflow (215) at playground.hew:11:1\n" +
          "hew:   in actor Walker#1 handler Walker.unbounded\n" +
          "hew:   supervised as Group#2/walker\n",
        exit: 0,
      },
      {
        id: "overflow",
        source: readFileSync(new URL("overflow.hew", import.meta.url), "utf8"),
        exit: 1,
        stdout: "",
      },
    ];
const assets = browserAssets(runtimePath);
const browser = await chromium.launch();
let passed = 0;
try {
  const page = await browser.newPage();
  await page.route("**/*", (route) => {
    const path = new URL(route.request().url()).pathname;
    if (path === "/")
      return route.fulfill({
        contentType: "text/html",
        body: "<!doctype html><title>Hew</title>",
      });
    if (!assets.has(path)) return route.abort();
    return route.fulfill({
      body: readFileSync(assets.get(path)),
      contentType: path.endsWith("js") ? "text/javascript" : "application/wasm",
    });
  });
  async function init() {
    await page.goto("http://localhost/");
    await page.evaluate(async () => {
      const { default: init, Compiler } =
        await import("/hew_browser_compiler.js");
      const { runInWorker } = await import("/index.js");
      await init();
      const raw = new Uint8Array(
        await (await fetch("/runtime.wasm")).arrayBuffer(),
      );
      const compiler = new Compiler(raw);
      const runtime = await WebAssembly.compile(raw);
      let worker;
      window.testCase = async (c) => {
        let stage = "compile",
          stdout = "",
          stderr = "",
          size,
          ms;
        try {
          const t = performance.now();
          const { bytes, diagnostics } =
            c.project && Object.keys(c.project).length
              ? compiler.compile_project(
                  c.entry,
                  Object.keys(c.project),
                  Object.values(c.project),
                )
              : compiler.compile(c.source);
          ms = performance.now() - t;
          if (!bytes) throw new Error(JSON.stringify(diagnostics));
          size = bytes.length;
          stage = "validate";
          if (!WebAssembly.validate(bytes)) await WebAssembly.compile(bytes);
          const program = await WebAssembly.compile(bytes);
          stage = "run";
          const out = new TextDecoder("utf-8", {
              fatal: true,
              ignoreBOM: true,
            }),
            err = new TextDecoder("utf-8", { fatal: true, ignoreBOM: true });
          const files = Object.fromEntries(
            Object.entries(c.files ?? {}).map(([key, b]) => [
              key,
              new Uint8Array(b),
            ]),
          );
          worker ??= new Worker("/worker.js", { type: "module" });
          const { result } = runInWorker(
            worker,
            {
              runtime,
              program,
              files,
              args: c.args ?? ["main"],
              env: c.env ?? { HEW_DETERMINISTIC: "schedule=fifo" },
              timeLimitMs: c.timeLimitMs ?? 10000,
            },
            {
              stdout: (b) => (stdout += out.decode(b, { stream: true })),
              stderr: (b) => (stderr += err.decode(b, { stream: true })),
            },
          );
          const r = await result;
          stdout += out.decode();
          stderr += err.decode();
          if (r.status !== "exited" || r.error) {
            worker.terminate();
            worker = null;
          }
          const exit = r.status === "exited" ? r.exitCode : r.status;
          const ok =
            !r.error &&
            exit === c.exit &&
            stdout === c.stdout &&
            (c.overflowReports
              ? c.overflowReports.includes(stderr)
              : c.stderr == null || stderr === c.stderr) &&
            (c.id !== "overflow" || stderr.includes("IntegerOverflow (201)"));
          if (!ok) window.stackBytes = bytes;
          return {
            id: c.id,
            ok,
            stage,
            ms,
            size,
            exit,
            ...(!ok || c.id === "overflow"
              ? { stdout, stderr, error: r.error }
              : {}),
          };
        } catch (e) {
          return {
            id: c.id,
            ok: false,
            stage,
            error: String(e),
            reload: e instanceof WebAssembly.RuntimeError,
          };
        }
      };
    });
  }
  await init();
  if (!manifest) await page.evaluate(checkEdits);
  for (const [index, c] of cases.entries()) {
    if (index > 0 && index % 50 === 0) await init();
    const r = await page.evaluate((c) => window.testCase(c), c);
    if (
      !r.ok &&
      limited.has(r.id) &&
      !r.error &&
      r.exit === 1 &&
      /^hew: failure: StackOverflow \(215\) at .+:\d+:\d+$/m.test(r.stderr)
    ) {
      r.nodeMatch = await checkNode(
        c,
        await page.evaluate(() => Array.from(window.stackBytes)),
      );
      if (r.nodeMatch) nodeMatches++;
    }
    console.log(JSON.stringify(r));
    if (r.ok) passed++;
    if (r.reload) await init();
  }
} finally {
  await browser.close();
}
console.log(JSON.stringify({ passed, nodeMatches, total: cases.length }));
if (passed + nodeMatches !== cases.length || !cases.length)
  process.exitCode = 1;

// A new JS module creates a fresh wasm instance, including its editor cache.
// Reuse the compiled wasm so this exercises state isolation without rebuilding it.
async function checkEdits() {
  const module = await WebAssembly.compileStreaming(
    fetch("/hew_browser_compiler_bg.wasm"),
  );
  const runtime = new Uint8Array(
    await (await fetch("/runtime.wasm")).arrayBuffer(),
  );
  async function open(name) {
    const api = await import("/hew_browser_compiler.js?" + name);
    await api.default({ module_or_path: module });
    const compiler = new api.Compiler(runtime);
    return { api, compiler };
  }
  const shared = await open("shared");
  shared.compiler.warm_up();
  const source = "import data.{value}; fn main() { println(value()); }";
  const edits = ["1", "missing", "2", "(", "1"];
  for (const [index, expr] of edits.entries()) {
    const sibling = "pub fn value() -> i64 { " + expr + " }";
    const files = new Map([["data.hew", sibling]]);
    function results({ api, compiler }) {
      const analysis = api.analyze(source, files);
      const compiled = compiler.compile_project(
        "main.hew",
        ["main.hew", "data.hew"],
        [source, sibling],
      );
      if (String(compiled.used_files) !== (compiled.bytes ? "data.hew" : ""))
        throw Error("Unexpected used files " + compiled.used_files);
      const checked = api.type_check(source, files);
      if (Boolean(compiled.bytes) !== (expr === "1" || expr === "2"))
        throw Error(
          "Unexpected project diagnostics " +
            JSON.stringify(compiled.diagnostics),
        );
      return JSON.stringify({ analysis, compiled, checked });
    }
    const fresh = await open(index);
    if (results(shared) !== results(fresh))
      throw Error("Editor or compiler retained project data at edit " + index);
    fresh.compiler.free();
  }
  shared.compiler.free();
}
