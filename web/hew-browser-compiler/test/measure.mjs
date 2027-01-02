// Serve the production files over loopback with real Brotli decoding. Only
// static assets cross HTTP. The source and output stay inside Chromium.
import { spawn } from "node:child_process";
import { once } from "node:events";
import { accessSync, mkdtempSync, readFileSync, rmSync } from "node:fs";
import { join } from "node:path";
import { createServer } from "node:http";
import { cpus, loadavg, tmpdir } from "node:os";
import { brotliCompressSync } from "node:zlib";
import { browserAssets, chromium } from "./assets.mjs";

const root = new URL("../../../examples/playground/", import.meta.url);
const read = (path) => readFileSync(new URL(path, root), "utf8");
const programs = JSON.parse(read("manifest.json")).map((p) => ({
  id: p.id,
  source: read(p.source_path),
  stdout: read(p.expected_path),
}));
programs.push({
  id: "milestone",
  source: read(new URL("milestone.hew", import.meta.url)),
  stdout: "ANSWER:\n123\n4.5\n",
});
const filter = new RegExp(process.argv[3] ?? ".");
const selected = programs.filter((p) => filter.test(p.id));
if (!selected.length) throw new Error("No matching programs");
const log = (data) => console.log(JSON.stringify(data));
const median = (values) => {
  const a = values.slice().sort((x, y) => x - y);
  return +(
    (a[Math.floor(a.length / 2)] + a[Math.floor((a.length - 1) / 2)]) /
    2
  ).toFixed(2);
};

// This function is served as a module worker. Time public WebAssembly calls
// around the unmodified loader. Include delivery to the page in click time.
function workerMain(port) {
  const now = () => performance.timeOrigin + performance.now();
  let compiler, runtime, run;
  port.onmessage = async ({ data: { source, stream, prepare } }) => {
    const times = {};
    const timed = async (key, fn) => {
      const start = now();
      const value = await fn();
      times[key] = now() - start;
      return value;
    };
    const instantiate = WebAssembly.instantiate;
    try {
      if (!compiler) {
        const [api, host] = await Promise.all([
          import("/hew_browser_compiler.js"),
          import("/index.js"),
        ]);
        run = host.run;
        const load = async (file, key) => {
          const response = await fetch(file);
          if (stream) {
            // Only the runtime also needs its original bytes for Compiler.
            const bytes =
              key === "runtime" ? response.clone().arrayBuffer() : null;
            const module = await WebAssembly.compileStreaming(response);
            const [resource] = performance.getEntriesByName(response.url);
            times[key] = Math.max(0, performance.now() - resource.responseEnd);
            return { bytes: await bytes, module };
          }
          const bytes = await response.arrayBuffer();
          const module = await timed(key, () => WebAssembly.compile(bytes));
          return { bytes, module };
        };
        const start = now();
        const [tool, lib] = await Promise.all([
          load("/hew_browser_compiler_bg.wasm", "compiler"),
          load("/runtime.wasm", "runtime"),
        ]);
        times.fetch =
          Math.max(
            ...performance
              .getEntriesByType("resource")
              .filter((e) => e.name.endsWith(".wasm"))
              .map((e) => e.responseEnd),
          ) +
          performance.timeOrigin -
          start;
        runtime = lib.module;
        compiler = await timed("init", async () => {
          await api.default({ module_or_path: tool.module });
          return new api.Compiler(new Uint8Array(lib.bytes));
        });
      }
      if (prepare) {
        await timed("warmup", () => compiler.warm_up());
        port.postMessage({ times });
        return;
      }
      const { bytes, diagnostics } = await timed("hew", () =>
        compiler.compile(source),
      );
      if (!bytes) throw Error(JSON.stringify(diagnostics));
      const program = await timed("program", () => WebAssembly.compile(bytes));
      let started, first;
      WebAssembly.instantiate = async (module, imports) => {
        const instance = await timed(
          module === runtime ? "runtimeInit" : "programInit",
          () => instantiate(module, imports),
        );
        if (module !== program) return instance;
        const ex = instance.exports;
        return {
          exports: {
            ...ex,
            _start() {
              started = now();
              return ex._start();
            },
          },
        };
      };
      const result = await run({
        runtime,
        program,
        args: ["main"],
        env: { HEW_DETERMINISTIC: "schedule=fifo" },
        timeLimitMs: 15000,
        stdout(chunk) {
          if (first === undefined) {
            first = now();
            times.output = first - started;
          }
          if (chunk.includes(10)) times.line ??= now() - started;
          port.postMessage({ chunk });
        },
      });
      if (result.exitCode !== 0 || first === undefined)
        throw Error(JSON.stringify(result));
      port.postMessage({ times });
    } catch (error) {
      port.postMessage({ error: String(error) });
    } finally {
      WebAssembly.instantiate = instantiate;
    }
  };
}

const files = new Map();
for (const [path, file] of browserAssets(process.argv[2])) {
  if (path === "/worker.js") continue;
  const raw = readFileSync(file),
    br = brotliCompressSync(raw);
  files.set(path, br);
  log({ path, raw: raw.length, brotli: br.length });
}
files.set(
  "/measure.js",
  brotliCompressSync(
    `export default ${workerMain}
  if (typeof document === "undefined") workerMain(self);`,
  ),
);
const server = createServer(({ url }, res) => {
  if (url === "/")
    return res.end("<!doctype html><button>Run</button><pre></pre>");
  if (!files.has(url)) return res.writeHead(404).end();
  res.writeHead(200, {
    "content-type": url.endsWith(".wasm")
      ? "application/wasm"
      : "text/javascript",
    "content-encoding": "br",
    "cache-control": "no-store",
  });
  res.end(files.get(url));
});
async function measurePage({ source, stdout, stream, direct, cold }) {
  let worker;
  // Chromium can throttle the page while leaving its worker at
  // full speed. Run the same code on the page as a control.
  if (direct) {
    const { default: attach } = await import("/measure.js");
    const { port1, port2 } = new MessageChannel();
    attach(port1);
    worker = port2;
  }
  const button = document.querySelector("button"),
    output = document.querySelector("pre");
  function request(text, prepare = false) {
    return new Promise((resolve, reject) => {
      const timer = setTimeout(
        () => reject(Error("Run deadline exceeded")),
        60000,
      );
      const send = () => {
        const start = performance.now();
        worker ??= new Worker("/measure.js", { type: "module" });
        const decoder = new TextDecoder();
        output.textContent = "";
        let total;
        worker.onerror = (e) => reject(Error(e.message));
        worker.onmessage = ({ data }) => {
          if (data.error) return reject(Error(data.error));
          if (data.chunk) {
            output.textContent += decoder.decode(data.chunk, {
              stream: true,
            });
            total ??= performance.now() - start;
          } else {
            clearTimeout(timer);
            if (!prepare && output.textContent + decoder.decode() !== stdout)
              return reject(Error("Unexpected output " + output.textContent));
            if (prepare) total = performance.now() - start;
            resolve({ ...data.times, total });
          }
        };
        worker.postMessage({ source: text, stream, prepare });
      };
      if (prepare) send();
      else {
        button.onclick = send;
        button.click();
      }
    });
  }
  const results = [];
  if (cold) {
    results.push(["cold", await request(source)]);
  } else {
    results.push(["prepare", await request(source, true)]);
    results.push(["first", await request(source)]);
    results.push(["repeat", await request(source)]);
    for (let edit = 1; edit <= 2; edit++) {
      const edited = source.replace(
        "fn main() {",
        `fn main() { let _revision = ${edit};`,
      );
      if (edited === source) throw Error("No editable main");
      results.push(["edit", await request(edited)]);
    }
  }
  if (direct) worker.close();
  else worker.terminate();
  return results;
}

// Playwright's Network.enable records response bodies. In Chromium 153
// crossing 20 MB changes the recording cost by tens of milliseconds, even
// for a plain fetch. Drive its Chromium over the DevTools pipe without that
// domain. Each command has one response, delimited by a zero byte.
const executable =
  process.env.CHROMIUM_EXECUTABLE_PATH ?? chromium.executablePath();
accessSync(executable);
const profile = mkdtempSync(join(tmpdir(), "hew-measure-"));
const browser = spawn(
  executable,
  [
    "--headless",
    "--no-first-run",
    "--no-default-browser-check",
    "--disable-background-networking",
    "--no-startup-window",
    "--user-data-dir=" + profile,
    "--remote-debugging-pipe",
  ],
  { stdio: ["ignore", "ignore", "inherit", "pipe", "pipe"] },
);
const exited = once(browser, "exit");
const input = browser.stdio[4].setEncoding("utf8");
async function* messages() {
  let pending = "";
  for await (const chunk of input) {
    const parts = (pending + chunk).split("\0");
    pending = parts.pop();
    for (const part of parts) yield JSON.parse(part);
  }
  throw Error("Chromium closed the DevTools pipe");
}
const replies = messages();
let commandId = 0;
async function send(method, params = {}, sessionId) {
  browser.stdio[3].write(
    JSON.stringify({ id: ++commandId, method, params, sessionId }) + "\0",
  );
  // Commands run serially. Ignore unsolicited events.
  for (;;) {
    const { value } = await replies.next();
    if (value.id !== commandId) continue;
    if (value.error) throw Error(value.error.message);
    return value.result;
  }
}
async function sample(rate, args) {
  const { browserContextId } = await send("Target.createBrowserContext");
  const { targetId } = await send("Target.createTarget", {
    browserContextId,
    url: "about:blank",
  });
  const { sessionId } = await send("Target.attachToTarget", {
    targetId,
    flatten: true,
  });
  const call = (method, params) => send(method, params, sessionId);
  await call("Emulation.setCPUThrottlingRate", { rate });
  await call("Page.enable");
  await call("Page.navigate", {
    url: `http://127.0.0.1:${server.address().port}/`,
  });
  while ((await replies.next()).value.method !== "Page.loadEventFired") {
    // Wait for the page before starting either stopwatch.
  }
  const { result, exceptionDetails } = await call("Runtime.evaluate", {
    expression: `(${measurePage})(${JSON.stringify(args)})`,
    awaitPromise: true,
    returnByValue: true,
    timeout: 120000,
  });
  await send("Target.disposeBrowserContext", { browserContextId });
  if (exceptionDetails) throw Error(result.description);
  return result.value;
}

try {
  await new Promise((resolve) => server.listen(0, "127.0.0.1", resolve));
  const stream = process.env.STREAM === "1";
  const direct = process.env.PAGE === "1";
  log({
    chrome: (await send("Browser.getVersion")).product,
    cpu: cpus()[0].model,
    cores: cpus().length,
    load: loadavg(),
    stream,
    direct,
  });
  for (const rate of (process.env.RATES ?? "1,4,6").split(",").map(Number)) {
    const rows = [];
    for (const { id, source, stdout } of selected) {
      const repeats = Number(
        process.env.TRIALS ??
          (selected.length === 1 ||
          id === "milestone" ||
          id === "basics/hello_world"
            ? 5
            : 1),
      );
      for (let trial = 0; trial < repeats; trial++) {
        // Never reuse the cold run's instance for the first loaded click.
        for (const cold of [true, false]) {
          const samples = await sample(rate, {
            source,
            stdout,
            stream,
            direct,
            cold,
          }).catch((error) => {
            throw Error(id + " " + error.message);
          });
          for (const [mode, times] of samples) {
            const row = { id, rate, trial, mode, times };
            rows.push(row);
            log(row);
          }
        }
      }
    }
    for (const mode of ["cold", "prepare", "first", "repeat", "edit"]) {
      const cases = rows.filter((r) => r.mode === mode);
      for (const group of ["basics/hello_world", "playground", "milestone"]) {
        const entries = cases.filter((r) =>
          group === "playground" ? r.id !== "milestone" : r.id === group,
        );
        if (!entries.length) continue;
        // Each example has the same weight even if it also ran in isolation.
        const ids = [...new Set(entries.map((r) => r.id))];
        const ms = Object.fromEntries(
          Object.keys(entries[0].times).map((key) => [
            key,
            median(
              ids.map((id) =>
                median(
                  entries.filter((r) => r.id === id).map((r) => r.times[key]),
                ),
              ),
            ),
          ]),
        );
        log({ group, rate, mode, n: entries.length, ms, load: loadavg() });
      }
    }
  }
} finally {
  server.close();
  try {
    if (browser.exitCode === null) await send("Browser.close");
  } catch (error) {
    browser.kill();
    throw error;
  } finally {
    await exited;
    rmSync(profile, { recursive: true, force: true });
  }
}
