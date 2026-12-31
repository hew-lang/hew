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

const analysis = await loadPackage("wasm", true);
const browser = await loadPackage("browser-compiler", true);
assert.equal(browser.version, analysis.version);
assert.deepEqual(browser.source, analysis.source);
assert.throws(() => new browser.module.Compiler(new Uint8Array()), /wasm|magic|end-of-file/i);
const wasmHost = await loadPackage("wasm-host");
assert.equal(analysis.version, wasmHost.version, "analysis and wasm-host package versions differ");
assert.deepEqual(analysis.source, wasmHost.source, "analysis and wasm-host source revisions differ");
assert.match(analysis.source?.commit ?? "", /^[a-f0-9]{40}$/, "package source revision is missing");
assert.equal(typeof analysis.source.dirty, "boolean", "package source state is missing");

const runtime = await readFile(join(browser.root, "hew_runtime.wasm"));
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

const analyzed = JSON.parse(analysis.module.analyze(hello));
assert.deepEqual(analyzed.diagnostics, [], "staged browser analysis rejected hello");
const invalid = JSON.parse(analysis.module.analyze("fn main( {"));
assert.ok(invalid.diagnostics.length > 0, "staged browser analysis accepted invalid syntax");
