// Serve only static assets through Playwright. All compilation happens in the page.
import { createRequire } from "node:module";
import { readFileSync } from "node:fs";
import { resolve } from "node:path";
import { Worker } from "node:worker_threads";
import { runInWorker } from "../../hew-wasm-host/src/index.js";
const host = new URL("../../hew-wasm-host/", import.meta.url);
const { chromium } = createRequire(host)("playwright");
const [runtimePath, manifest, pattern] = process.argv.slice(2);
const pkg = resolve(
  process.env.CARGO_TARGET_DIR ?? "target",
  "browser-compiler",
);
const limited = new Set(
  readFileSync(new URL("test/browser-stack-limited.txt", host), "utf8").split(
    /\r?\n/,
  ),
);
let nodeMatches = 0;
let nodeRuntime;

// Give the same bytes the stack allowance of the stock Node host. Report
// this separately so a browser stack trap never counts as a matching exit.
async function checkNode(c, bytes) {
  const runtime = (nodeRuntime ??= await WebAssembly.compile(
    readFileSync(runtimePath),
  ));
  const program = await WebAssembly.compile(Uint8Array.from(bytes));
  const worker = new Worker(new URL("src/worker.js", host), {
    resourceLimits: { stackSizeMb: 256 },
  });
  try {
    const output = [];
    const { result } = runInWorker(
      worker,
      {
        runtime,
        program,
        env: c.env,
        args: c.args,
        timeLimitMs: c.timeLimitMs,
      },
      { stdout: (b) => output.push(b) },
    );
    const r = await result;
    return (
      r.status === "exited" &&
      r.exitCode === c.exit &&
      Buffer.concat(output).toString() === c.stdout
    );
  } finally {
    await worker.terminate();
  }
}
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
        id: "overflow",
        source: readFileSync(new URL("overflow.hew", import.meta.url), "utf8"),
        exit: 1,
        stdout: "",
      },
    ];
const assets = new Map([["/runtime.wasm", resolve(runtimePath)]]);
for (const name of ["worker.js", "index.js", "wasi.js"])
  assets.set("/" + name, new URL("src/" + name, host));
for (const name of ["hew_browser_compiler.js", "hew_browser_compiler_bg.wasm"])
  assets.set("/" + name, resolve(pkg, name));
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
          const out = new TextDecoder(),
            err = new TextDecoder();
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
          if (r.status !== "exited") {
            worker.terminate();
            worker = null;
          }
          const exit = r.status === "exited" ? r.exitCode : r.status;
          const ok =
            exit === c.exit &&
            stdout === c.stdout &&
            (c.id !== "overflow" || stderr.includes("IntegerOverflow (201)"));
          if (exit === "trapped" && /call stack|recursion/i.test(r.error))
            window.stackBytes = bytes;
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
  for (const [index, c] of cases.entries()) {
    if (index > 0 && index % 50 === 0) await init();
    const r = await page.evaluate((c) => window.testCase(c), c);
    if (
      !r.ok &&
      limited.has(r.id) &&
      r.exit === "trapped" &&
      /call stack|recursion/i.test(r.error)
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
