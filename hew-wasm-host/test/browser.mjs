// Runs side modules in real browsers through the worker host and compares
// each run with what the case expects.
//
//   node test/browser.mjs --runtime hew_runtime.wasm --cases cases.json [--browser chromium|webkit|firefox]
//
// cases.json: [{ id, module, args?, env?, stdin?, files?: {name: path},
//                stdout, exit, timeLimitMs? }]
// Prints one line per mismatch and a summary; exits non-zero on any mismatch.

import { readFileSync } from 'node:fs';
import { createServer } from 'node:http';
import { createRequire } from 'node:module';
import { extname, resolve } from 'node:path';

const flags = Object.fromEntries(
  process.argv
    .slice(2)
    .join('\0')
    .split(/\0?--/)
    .filter(Boolean)
    .map((pair) => pair.split('\0')),
);
const browserName = flags.browser ?? 'chromium';
const cases = JSON.parse(readFileSync(flags.cases, 'utf8'));
const root = resolve(new URL('..', import.meta.url).pathname);

// Everything the page fetches: the package sources, the runtime, and the
// modules and fixture files the cases name.
const served = new Map([['/runtime.wasm', resolve(flags.runtime)]]);
const payload = cases.map((c, index) => {
  served.set(`/m/${index}.wasm`, resolve(c.module));
  const files = Object.fromEntries(
    Object.entries(c.files ?? {}).map(([name, path], k) => {
      served.set(`/f/${index}/${k}`, resolve(path));
      return [name, `/f/${index}/${k}`];
    }),
  );
  return { ...c, module: `/m/${index}.wasm`, files: c.files ? files : undefined };
});
const types = { '.js': 'text/javascript', '.wasm': 'application/wasm', '.html': 'text/html' };
const server = createServer((req, res) => {
  const path = req.url === '/' ? null : served.get(req.url) ?? (req.url.startsWith('/src/') ? root + req.url : null);
  if (req.url === '/') {
    res.writeHead(200, { 'content-type': 'text/html' }).end('<!doctype html><title>hew host</title>');
    return;
  }
  if (req.url === '/throws.js') {
    res.writeHead(200, { 'content-type': 'text/javascript' }).end("throw new Error('worker start-up failed');");
    return;
  }
  try {
    const body = readFileSync(path);
    res.writeHead(200, { 'content-type': types[extname(path)] ?? 'application/octet-stream' }).end(body);
  } catch {
    res.writeHead(404).end();
  }
});
await new Promise((ok) => server.listen(0, '127.0.0.1', ok));
const origin = `http://127.0.0.1:${server.address().port}`;

const playwright = createRequire(import.meta.url)('playwright');
const browser = await playwright[browserName].launch();
const page = await browser.newPage();
await page.goto(origin);

const results = await page.evaluate(async (cases) => {
  const { runInWorker } = await import('/src/index.js');
  const runtime = await WebAssembly.compileStreaming(fetch('/runtime.wasm'));
  const bytes = async (url) => new Uint8Array(await (await fetch(url)).arrayBuffer());
  const out = [];
  for (const c of cases) {
    const files = c.files
      ? Object.fromEntries(await Promise.all(Object.entries(c.files).map(async ([n, u]) => [n, await bytes(u)])))
      : undefined;
    const program = await WebAssembly.compile(await bytes(c.module));
    const worker = new Worker('/src/worker.js', { type: 'module' });
    const stdoutDecoder = new TextDecoder();
    const stderrDecoder = new TextDecoder();
    let stdout = '';
    let stderr = '';
    let firstOutputMs = null;
    const started = performance.now();
    const { result } = runInWorker(
      worker,
      {
        runtime,
        program,
        args: c.args ?? ['main'],
        env: c.env ?? {},
        stdin: c.stdin,
        files,
        timeLimitMs: c.timeLimitMs ?? 20000,
      },
      {
        stdout: (b) => {
          firstOutputMs ??= performance.now() - started;
          stdout += stdoutDecoder.decode(b, { stream: true });
        },
        stderr: (b) => {
          stderr += stderrDecoder.decode(b, { stream: true });
        },
      },
    );
    let outcome;
    try {
      outcome = await result;
    } catch (error) {
      outcome = { status: 'failed', exitCode: null, error: String(error.message ?? error) };
    }
    stdout += stdoutDecoder.decode();
    stderr += stderrDecoder.decode();
    worker.terminate();
    out.push({ id: c.id, ...outcome, files: undefined, stdout, stderr, firstOutputMs, totalMs: performance.now() - started });
  }
  return out;
}, payload);

// The page sends requests to a program that serves them, and gives up on one.
const servingIndex = cases.findIndex((c) => c.id.startsWith('http-serves-host'));
const fromPage = servingIndex < 0 ? null : await page.evaluate(async (module) => {
  const { runInWorker } = await import('/src/index.js');
  const text = (bytes) => new TextDecoder().decode(bytes);
  const [runtime, program] = await Promise.all(
    ['/runtime.wasm', module].map((url) => WebAssembly.compileStreaming(fetch(url))),
  );
  const worker = new Worker('/src/worker.js', { type: 'module' });
  const ports = [];
  let listening;
  const port = new Promise((ok) => (listening = ok));
  const { result, request } = runInWorker(
    worker,
    // The server outlives this limit, because it only waits.
    { runtime, program, args: ['main', 'host'], timeLimitMs: 300 },
    { onListen: (port, open) => { ports.push(open); listening(port); } },
  );
  const to = await port;
  const ask = async (target, extra, options) => {
    const { status, headers, body } = await request({ port: to, target, ...extra }, options);
    return `${status} ${new Map(headers).get('content-type')} ${text(body)}`;
  };
  const out = [await ask('/')];
  await new Promise((ok) => setTimeout(ok, 500));
  out.push(await ask('/echo', { method: 'POST', headers: [['content-type', 'text/x']], body: 'héllo' }));
  out.push(await ask('/', { method: 'HEAD' }));
  const chunks = [];
  let head;
  out.push(await ask('/stream', {}, { onHead: ({ status }) => (head = status), onChunk: (c) => chunks.push(text(c)) }));
  out.push([head, ...chunks].join(' '));
  out.push(await ask('/drop'));
  const abort = new AbortController();
  const left = request({ port: to, target: '/' }, { signal: abort.signal });
  abort.abort();
  out.push(await left.catch((error) => error.message));
  out.push(await request({ port: 1 }).catch((error) => error.message));
  out.push(await ask('/stop'));
  const { status, exitCode } = await result;
  worker.terminate();
  return [...out, `${status} ${exitCode} ${ports}`, await ask('/').catch((error) => error.message)];
}, payload[servingIndex].module);

// `/src/missing.js` is a 404; `/throws.js` loads and then throws.
const workerErrors = await page.evaluate(async () => {
  const { runInWorker } = await import('/src/index.js');
  const errorFrom = (script) =>
    runInWorker(new Worker(script, { type: 'module' }), {}).result.then(
      () => 'no error',
      (error) => error.message,
    );
  return { missing: await errorFrom('/src/missing.js'), throws: await errorFrom('/throws.js') };
});

await browser.close();
server.close();

const stackLimited = new Set(
  readFileSync(new URL('browser-stack-limited.txt', import.meta.url), 'utf8')
    .split('\n')
    .filter((line) => line && !line.startsWith('#')),
);
let failed = 0;
if (workerErrors.missing !== 'the Hew worker could not load' || !workerErrors.throws.includes('worker start-up failed')) {
  failed++;
  console.log(`worker errors: ${JSON.stringify(workerErrors)}`);
}
const wantServed = [
  '200 text/html; charset=utf-8 <h1>Visit 1</h1>',
  '201 text/plain; charset=utf-8 POST text/x héllo',
  '200 text/html; charset=utf-8 ',
  '200 text/plain; charset=utf-8 ',
  '200 chunk 0; chunk 1; chunk 2;',
  '500 undefined ',
  'the request was cancelled',
  'nothing listens on port 1 (connection refused)',
  '200 text/plain; charset=utf-8 bye',
  'exited 0 true,false',
  'the program is not running',
];
if (fromPage && JSON.stringify(fromPage) !== JSON.stringify(wantServed)) {
  failed++;
  console.log(`requests from the page: ${JSON.stringify(fromPage, null, 2)}`);
}
const limitedButPassed = [];
for (const [index, r] of results.entries()) {
  const want = cases[index];
  const exit = r.status === 'exited' ? r.exitCode : r.status;
  const matched = !r.error && exit === want.exit && r.stdout === want.stdout;
  if (stackLimited.has(r.id.split(' ')[0])) {
    if (matched) limitedButPassed.push(r.id);
    else if (exit !== 1 || r.error !== 'StackOverflow (215)' || !r.stderr.endsWith('hew: failure: StackOverflow (215)\n')) {
      failed++;
      console.log(`${r.id}: expected a StackOverflow report and exit 1, got ${exit} (${r.error ?? ''})`);
    }
    continue;
  }
  if (!matched) {
    failed++;
    console.log(`${r.id}: ${exit !== want.exit ? `exit ${exit} (${r.error ?? ''}), want ${want.exit}` : 'stdout differs'}`);
    console.log(`  stdout ${JSON.stringify(r.stdout.slice(-200))}\n  want   ${JSON.stringify(want.stdout.slice(-200))}\n  stderr ${JSON.stringify(r.stderr.slice(-300))}`);
  }
}
const first = results.map((r) => r.firstOutputMs).filter((t) => t !== null).sort((a, b) => a - b);
const total = results.map((r) => r.totalMs).sort((a, b) => a - b);
const p = (list, q) => list[Math.min(list.length - 1, Math.floor(list.length * q))]?.toFixed(1);
console.log(
  `${browserName}: ${results.length} cases, ${failed} unexpected; first output p50 ${p(first, 0.5)} ms, p90 ${p(first, 0.9)} ms; run p50 ${p(total, 0.5)} ms, max ${p(total, 1)} ms`,
);
if (limitedButPassed.length) console.log(`listed as stack-limited but matched here: ${limitedButPassed.join(', ')}`);
process.exitCode = failed ? 1 : 0;
