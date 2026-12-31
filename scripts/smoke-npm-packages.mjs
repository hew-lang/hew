#!/usr/bin/env node
/** Execute the staged web packages together before npm publication. */

import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import { homedir } from "node:os";
import { dirname, join, resolve, sep } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";
import { Worker } from "node:worker_threads";

const sourceRoot = resolve(dirname(fileURLToPath(import.meta.url)), "..");
const stagingRoot = resolve(sourceRoot, process.argv[2] ?? process.env.HEW_NPM_STAGE_ROOT ?? "target/npm/@hew-lang");

// A tag publishes these packages. The compiler works only with the runtime
// from the same release, so that release must have built one to test it with.
if (process.env.GITHUB_REF_TYPE === "tag") {
  assert.ok(process.env.HEW_TEST_RUNTIME, "a tagged release needs HEW_TEST_RUNTIME; the portable release libraries job did not succeed");
}

async function loadPackage(name, wasm = false) {
  const root = join(stagingRoot, name);
  const metadata = JSON.parse(await readFile(join(root, "package.json"), "utf8"));
  const entry = wasm ? (metadata.exports?.["."]?.import ?? metadata.module ?? metadata.main) : metadata.exports["."].import;
  const module = await import(pathToFileURL(join(root, entry)).href);
  if (wasm) {
    const bytes = await readFile(join(root, entry.replace(/\.js$/, "_bg.wasm")));
    // Panic locations must be portable across builders and npm consumers.
    for (const prefix of [
      sourceRoot,
      process.env.CARGO_HOME || join(homedir(), ".cargo"),
      process.env.RUSTUP_HOME || join(homedir(), ".rustup"),
    ]) {
      const local = resolve(prefix);
      if (["/hew", "/cargo", "/rustup"].includes(local)) continue;
      assert.ok(!bytes.includes(local + sep), "browser compiler embeds a local build path");
    }
    await module.default({ module_or_path: bytes });
  }
  return { module, metadata, root, version: metadata.version, source: metadata.hewSource };
}

const hello = 'fn main() { println("Hello, npm!"); }';
const counter = `
actor Counter {
    var count: i64;

    receive fn increment(n: i64) -> i64 {
        count = count + n;
        count
    }
}

fn main() {
    let counter = spawn Counter { count: 0 };
    println(match counter.increment(5) { .Ok(value) => value, .Err(_) => 0 - 1 });
    println(match counter.increment(3) { .Ok(value) => value, .Err(_) => 0 - 1 });
}
`;

const bridged = `
import std.crypto.hash;
import std.net.url;
import std.encoding.xml;
fn main() {
    println('é'.is_letter());
    let digest = hash.sha256("abc".to_bytes());
    println(digest[0]);
    let parsed = url.parse("https://hew.example/path").expect("valid URL");
    println(parsed.host());
    let doc = xml.parse("<web><host>hew.example</host></web>").expect("valid XML");
    let host = doc.get_child(0);
    doc.close();
    println(host.get_text());
}
`;

const analysis = await loadPackage("wasm", true);
const compiler = analysis;
const browser = await loadPackage("browser-compiler", true);
assert.equal(browser.version, analysis.version);
assert.deepEqual(browser.source, analysis.source);
assert.throws(() => new browser.module.Compiler(new Uint8Array()), /wasm|magic|end-of-file/i);
const vm = await loadPackage("sandbox-vm");
const wasmHost = await loadPackage("wasm-host");
assert.equal(analysis.version, compiler.version, "analysis and compiler package versions differ");
assert.equal(compiler.version, vm.version, "compiler and VM package versions differ");
assert.equal(compiler.version, wasmHost.version, "compiler and wasm-host package versions differ");
assert.deepEqual(compiler.source, vm.source, "compiler and VM source revisions differ");
assert.deepEqual(compiler.source, wasmHost.source, "compiler and wasm-host source revisions differ");
assert.match(compiler.source?.commit ?? "", /^[a-f0-9]{40}$/, "package source revision is missing");
assert.equal(typeof compiler.source.dirty, "boolean", "package source state is missing");

if (process.env.HEW_TEST_RUNTIME) {
  const runtime = await readFile(process.env.HEW_TEST_RUNTIME);
  const producer = new browser.module.Compiler(runtime);
  try {
    for (const input of [
      "fn main( {",
      "fn main() { println(missing); }",
      "fn main() { let xs: Vec<i64> = Vec.new(); for i in 0..xs.len() { let _ = xs[i]; } }",
    ]) {
      const checked = JSON.parse(analysis.module.type_check(input));
      const compiled = producer.compile(input);
      assert.deepEqual(compiled.diagnostics, checked.diagnostics);
      assert.equal(compiled.bytes instanceof Uint8Array,
        !checked.diagnostics.some((item) => item.severity === "error"));
    }
    // The editor indexes spans in UTF-8 bytes, including on an import refusal.
    const unresolved = `extern "C" { fn unlinked() -> i64; }
fn main() { println("café"); unsafe { println(unlinked()); } }`;
    const refusal = producer.compile(unresolved);
    assert.equal(refusal.bytes, undefined);
    const site = refusal.diagnostics.find((item) => item.phase === "codegen");
    assert.equal(site?.severity, "error");
    assert.match(site.message, /unlinked/);
    assert.equal(site.start_offset, Buffer.from(unresolved).lastIndexOf("unlinked"));

    const { bytes, diagnostics } = producer.compile(counter);
    assert.ok(bytes && WebAssembly.validate(bytes), JSON.stringify(diagnostics));
    let stdout = "";
    const result = await wasmHost.module.run({
      runtime, program: bytes, timeLimitMs: 10000,
      stdout: (chunk) => { stdout += new TextDecoder().decode(chunk); },
    });
    assert.equal(result.exitCode, 0, result.error);
    assert.equal(stdout, "5\n8\n");
  } finally {
    producer.free();
  }
  console.log("PASS staged npm browser compiler and wasm-host");
}

const analyzed = JSON.parse(analysis.module.analyze(hello));
assert.deepEqual(analyzed.diagnostics, [], "staged browser analysis rejected hello");
const invalid = JSON.parse(analysis.module.analyze("fn main( {"));
assert.ok(invalid.diagnostics.length > 0, "staged browser analysis accepted invalid syntax");

for (const [name, source, stdout] of [
  ["hello", hello, "Hello, npm!\n"],
  ["stateful actor", counter, "5\n8\n"],
  ["Unicode, SHA-256, URL and XML", bridged, "true\n186\nhew.example\nhew.example\n"],
]) {
  const compiled = JSON.parse(
    compiler.module.compileToSandboxBytecode(source, "sandbox-vm-export"),
  );
  assert.deepEqual(compiled.diagnostics, [], `${name}: compiler diagnostics`);
  assert.ok(compiled.bytecode, `${name}: compiler produced no bytecode`);
  assert.equal(compiled.bytecode.schema_version, "hew.sandbox.bytecode.v1");
  const trace = await vm.module.runBytecode(compiled.bytecode, {
    replay: { step_budget: 1000 },
    ...vm.module.bridgesFromWasmModule(compiler.module),
  });
  assert.equal(trace.result, "ok", `${name}: ${JSON.stringify(trace.final_state)}`);
  assert.equal(trace.final_state.exit_code, 0, `${name}: unsuccessful exit`);
  assert.equal(trace.final_state.stdout.join(""), stdout, `${name}: stdout differs`);
  assert.deepEqual(trace.final_state.stderr, [], `${name}: unexpected stderr`);
  console.log(`PASS staged npm ${name}: expected stdout and exit 0`);
}

// Verify the published entry point, including the boundary between a
// replayable trace and a host that opts into live execution.
const job = await readFile(join(sourceRoot, "tests/core-acceptance/cases/wasi-authentication.hew"), "utf8");
const { bytecode } = JSON.parse(compiler.module.compileToSandboxBytecode(job, "sandbox-vm-export"));
assert.ok(bytecode, "authentication program failed to compile");
const bridges = vm.module.bridgesFromWasmModule(compiler.module);
const denied = await vm.module.runForResult(bytecode, bridges);
assert.equal(denied.result, "sandbox_rejected");
assert.deepEqual(denied.final_state.stdout, []);
const live = await vm.module.runForResult(bytecode, { ...bridges, live: true });
assert.equal(live.result, "ok", JSON.stringify(live.final_state));
assert.equal(live.final_state.exit_code, 0);
assert.equal(live.replay.replayable, false);
assert.deepEqual(live.replay.inputs, []);
assert.match(live.final_state.stdout.join(""), /password checks passed\n$/);

// Verify the staged @hew-lang/wasm-host package: WASI shim, identity checks and
// worker entry point.
const wasi = wasmHost.module.createWasi({ files: { "hello.txt": "ok" } });
assert.equal(wasi.replayable, true);
assert.equal(new TextDecoder().decode(wasi.files()["hello.txt"]), "ok");
assert.equal(typeof wasi.imports.fd_write, "function");
assert.equal(wasi.imports.unknown_wasi_call, undefined);

const identifiedModule = (id) => {
  const name = new TextEncoder().encode("hew.runtime");
  const payload = new TextEncoder().encode(id);
  const body = [name.length, ...name, ...payload];
  return new Uint8Array([0, 0x61, 0x73, 0x6d, 1, 0, 0, 0, 0, body.length, ...body]);
};
const rtA = await WebAssembly.compile(identifiedModule("hew-runtime smoke a"));
const rtB = await WebAssembly.compile(identifiedModule("hew-runtime smoke b"));
assert.equal(wasmHost.module.identity(rtA), "hew-runtime smoke a");
await assert.rejects(
  wasmHost.module.run({ runtime: rtA, program: rtB }),
  wasmHost.module.RuntimeMismatch,
);
const workerEntry = wasmHost.metadata.exports["./worker"];
assert.equal(typeof workerEntry, "string", "wasm-host ./worker export is missing");
const worker = new Worker(pathToFileURL(join(wasmHost.root, workerEntry)));
try {
  await assert.rejects(
    wasmHost.module.runInWorker(worker, { runtime: rtA, program: rtB }).result,
    wasmHost.module.RuntimeMismatch,
  );
} finally {
  await worker.terminate();
}
console.log("PASS staged npm wasm-host: WASI shim, dynamic linker and worker entry");

console.log(`PASS @hew-lang packages ${vm.version}: browser analysis, sandbox execution and wasm-host`);
