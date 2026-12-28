// Exercise the actual browser export with the matching VM after `make wasm`.
import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {mkdtempSync, readFileSync, rmSync, writeFileSync} from 'node:fs';
import {dirname, join, resolve} from 'node:path';
import {tmpdir} from 'node:os';
import {spawnSync} from 'node:child_process';
import {pathToFileURL} from 'node:url';
import test from 'node:test';

const compilerPath = resolve(process.env.HEW_PROJECT_COMPILER || 'hew-wasm/pkg/hew_wasm.js');
const vmPath = resolve(process.env.HEW_PROJECT_VM || 'hew-sandbox-vm/dist/interpreter/index.js');
const compiler = await import(pathToFileURL(compilerPath));
compiler.initSync({module: readFileSync(join(dirname(compilerPath), 'hew_wasm_bg.wasm'))});
const vm = await import(pathToFileURL(vmPath));
const {runBytecode, bridgesFromWasmModule} = vm;
const wasmBridges = bridgesFromWasmModule(compiler);
const compile = (entry, files) => JSON.parse(compiler.compileProjectToSandboxBytecode(JSON.stringify({entry, files}), 'sandbox-vm-export'));
const source = (path, source) => ({path, source});
const manifest = source('user/hew.toml', '[package]\nname = "user"\n');

// The complete `js` examples of a README, without their imports.
const readmeExamples = path => [...readFileSync(path, 'utf8').matchAll(/^```js\n(.*?)^```$/gms)]
  .map(([, code]) => code.replace(/^import .*;\n/gm, ''));
const AsyncFunction = (async () => {}).constructor;
const runExample = (code, names, returned) =>
  new AsyncFunction(...Object.keys(names), `${code}\nreturn ${returned};`)(...Object.values(names));

test('the README examples compile and run as written', async () => {
  const [first, live] = readmeExamples('hew-sandbox-vm/README.md');
  const hello = 'fn main() { println("hello"); }';
  const traces = [];
  const output = await runExample(first, {
    compileToSandboxBytecode: compiler.compileToSandboxBytecode,
    runBytecode: async (...args) => traces.push(await runBytecode(...args)),
    source: hello,
  }, 'diagnostics');
  assert.deepEqual(output, []);
  assert.equal(traces[0].final_state.exit_code, 0);

  const lines = [];
  const result = await runExample(live, {
    compiler: {...compiler, default: async () => {}},
    bridgesFromWasmModule,
    runForResult: vm.runForResult,
    console: {log: line => lines.push(line)},
  }, 'result');
  assert.equal(result.final_state.exit_code, 0);
  assert.match(lines[0], /^[0-9a-f]{8}-[0-9a-f]{4}-7/);

  const project = readmeExamples('hew-wasm/README.md').find(code => code.includes('compileProjectToSandboxBytecode'));
  const compiled = await runExample(project, {
    compileProjectToSandboxBytecode: compiler.compileProjectToSandboxBytecode,
  }, 'compiled');
  assert.deepEqual(compiled.diagnostics, []);
  assert.ok(compiled.bytecode);
});

test('import diagnostics use the supplied module and its UTF-8 byte offsets', () => {
  const entry = 'import stock.{balance};\nfn main() { println(balance()); }\n';
  const stock = '// café 東京\npub fn balance() -> i64 { "incorrect" }\n';
  const bytes = Buffer.from(stock);
  const files = new Map([['stock.hew', stock]]);
  const analysis = JSON.parse(compiler.analyze(entry, files));
  const checked = JSON.parse(compiler.type_check(entry, files));
  const compiled = JSON.parse(compiler.compileToSandboxBytecode(entry, 'sandbox-vm-export', files));
  const project = compile('main.hew', [source('main.hew', entry), source('stock.hew', stock)]);
  for (const output of [analysis, checked, compiled, project]) {
    const error = output.diagnostics.find(d => d.kind === 'E_TYPE_MISMATCH');
    assert.equal(error?.source_module, 'stock.hew');
    assert.equal(bytes.subarray(error.start_offset, error.end_offset).toString(), '"incorrect"');
    if (output === analysis || output === checked) {
      assert.equal(error.source_hash, createHash('sha256').update(bytes).digest('hex'));
    }
  }
  files.set('stock.hew', 'pub fn balance() -> i64 { 8 }');
  assert.ok(JSON.parse(compiler.compileToSandboxBytecode(entry, 'sandbox-vm-export', files)).bytecode);
});

test('completion insertions compile and execute with the intended call context', async () => {
  const welcome = '\n// Welcome to Hew Playground!\n// Tap an example or write your own code.\n\nfn main() {\n    println("Hello from Hew!");\n}\n';
  const welcomeItems = JSON.parse(compiler.complete(welcome, Buffer.byteLength(welcome)));
  assert.ok(welcomeItems.some(item => item.label === 'println'));
  assert.ok(welcomeItems.some(item => item.label === 'ActorError'));
  assert.ok(!welcomeItems.some(item => item.label.includes('::')));
  assert.ok(!welcomeItems.some(item => ['hew_actor_timer_release', 'close', 'closed', 'supervisor_stop', 'supervisor_child'].includes(item.label)));

  let code = `// café\nimport std.math;\nimport std.math.{sign as polarity, abs as magnitude};\ntype Boxed<T> { value: T; }\nimpl<T> Boxed<T> {\n    fn new(value: T) -> Boxed<T> { Boxed { value } }\n    fn get(self) -> T { self.value }\n}\n/// Return the given value.\nfn identity<T>(value: T) -> T { value }\nfn main() {\n    var values: Vec<i64> = Vec<i64>.missing();\n    values.push(1);\n    let item = Boxed.missing(41);\n    let n = item.missing();\n    println(missing(n));\n    println(values.len());\n    println(math.missing(-3));\n    println(missing(-4));\n    println(missing(-5));\n}\n`;
  function select(marker, wanted, absent = []) {
    const start = code.indexOf(marker);
    assert.notEqual(start, -1, marker);
    const tokenStart = start + marker.indexOf('missing');
    const offset = Buffer.byteLength(code.slice(0, tokenStart));
    const items = JSON.parse(compiler.complete(code, offset));
    const selected = items.find(item => item.label === wanted);
    assert.ok(selected, `missing ${wanted} in ${marker}`);
    if (wanted === 'identity') {
      assert.ok(selected.detail?.includes('identity'), JSON.stringify(selected));
      assert.ok(selected.documentation?.includes('Return the given value'), JSON.stringify(selected));
    }
    for (const label of absent) assert.ok(!items.some(item => item.label === label), `unexpected ${label} in ${marker}`);
    const insertion = selected.insert_text ?? selected.label;
    assert.equal(selected.insert_text_is_snippet, false);
    code = code.slice(0, tokenStart) + insertion + code.slice(tokenStart + 'missing'.length);
  }
  select('Vec<i64>.missing', 'new', ['push']);
  select('Boxed.missing', 'new', ['get']);
  select('item.missing', 'get', ['new']);
  select('println(missing', 'identity');
  select('math.missing', 'abs');
  select('println(missing(-4)', 'polarity');
  select('println(missing(-5)', 'magnitude');
  const output = JSON.parse(compiler.compileToSandboxBytecode(code, 'sandbox-vm-export'));
  const {trace, stdout} = await execute(output);
  assert.equal(trace.final_state.exit_code, 0);
  assert.equal(stdout, '41\n1\n3\n-1\n5\n');

  if (process.env.HEW_NATIVE_BIN) {
    const dir = mkdtempSync(join(tmpdir(), 'hew-completion-'));
    try {
      const path = join(dir, 'completion.hew');
      writeFileSync(path, code);
      const result = spawnSync(process.env.HEW_NATIVE_BIN, ['run', path], {encoding: 'utf8'});
      assert.equal(result.status, 0, result.stderr);
      assert.equal(result.stdout, '41\n1\n3\n-1\n5\n');
    } finally {
      rmSync(dir, {recursive: true, force: true});
    }
  }
});

async function execute(output, stdin = '') {
  assert.ok(output.bytecode, JSON.stringify(output.diagnostics));
  const trace = await runBytecode(output.bytecode, {
    ...wasmBridges,
    replay: {inputs: [{kind: 'stdin', data: stdin}]},
  });
  return {trace, stdout: trace.final_state.stdout.join('')};
}

test('language cohort executes through the browser compiler and VM', async t => {
  const cases = [
    ['tests/core-acceptance/cases/generic-closure-composition.hew', 'generic closure composition\n'],
    ['tests/core-acceptance/cases/default-argument-values.hew', '1\n2\n90\n721\n80\n1206\n90\n7\n90\n7\n90\n7\n90\n7\n90\n7\n0\n'],
    ['tests/core-acceptance/cases/duration-decimals.hew', 'exact duration decimals\n'],
    ['tests/vertical-slice/accept/semaphore_leases.hew', 'semaphore leases ok\n'],
    ['tests/core-acceptance/cases/machine-generic-step-limits.hew', 'generic machine rollback passed\n'],
    ['tests/core-acceptance/cases/math-selected-intrinsics.hew', '9\n4\n3\n7\n2.5\n3.5\n4\n'],
    ['tests/core-acceptance/cases/math-intrinsic-local-function.hew', '104\n'],
  ];
  for (const [path, expected] of cases) {
    await t.test(path, async () => {
      const output = compile('main.hew', [source('main.hew', readFileSync(path, 'utf8'))]);
      const {trace, stdout} = await execute(output);
      assert.equal(stdout, expected);
      assert.equal(trace.final_state.exit_code, 0);
    });
  }
});

test('file maps and projects keep the same imported supervisor declarations', async t => {
  const cases = [
    ['fixtures/imported-supervisor-stop-bound/main.hew', 'fixtures/imported-supervisor-stop-bound/lib.hew',
      'lib.hew', 'kept flushed\nstore stopped\nentry flushed\ncache stopped\n'],
    ['cases/default-argument-authority.hew', 'cases/default_argument_support/authority.hew',
      'default_argument_support/authority.hew', 'supplied defaults require no ambient authority\n'],
    ['cases/default-argument-constructors.hew', 'cases/default_argument_support/provider.hew',
      'default_argument_support/provider.hew', '1\n2\n4\n5\n10\n8\n6\n4\n5\nconstructor defaults passed\n'],
  ];
  const read = path => readFileSync(join('tests/core-acceptance', path), 'utf8');
  for (const [entry, support, name, expected] of cases) {
    await t.test(entry, async () => {
      const main = read(entry);
      const dependency = read(support);
      const files = new Map([[name, dependency]]);
      const buffer = JSON.parse(compiler.compileToSandboxBytecode(main, 'sandbox-vm-export', files));
      const project = compile('main.hew', [source('main.hew', main), source(name, dependency)]);
      for (const output of [buffer, project]) {
        const {trace, stdout} = await execute(output);
        assert.equal(trace.result, 'ok');
        assert.equal(trace.final_state.exit_code, 0);
        assert.equal(stdout, expected);
      }
    });
  }
});

test('named imports execute through the browser and retain the exact transitive closure', async () => {
  for (const [declaration, alias] of [['import user.nav;', 'nav'], ['import user . nav;', 'nav'], ['import user.nav as route;', 'route']]) {
    const output = compile('main.hew', [
      source('main.hew', `${declaration} fn main() { println(${alias}.go()); }`), manifest,
      source('user/nav.hew', 'import user.steps; pub fn go() -> string { steps.go() }'),
      source('user/steps.hew', 'pub fn go() -> string { "MOVE" }'),
      source('user/unused.hew', 'invalid unused source'),
    ]);
    const result = await execute(output);
    assert.equal(result.stdout, 'MOVE\n');
    assert.equal(result.trace.final_state.exit_code, 0);
    assert.deepEqual(output.resolved_files, ['main.hew', 'user/nav.hew', 'user/steps.hew']);
  }
});

test('directory peers and ordinary manifests share native module semantics', async () => {
  const output = compile('main.hew', [
    source('main.hew', 'import user.nav; fn main() { println(nav.go()); }'), manifest,
    source('user/nav/nav.hew', 'pub fn go() -> string { command() }'),
    source('user/nav/steps.hew', 'fn command() -> string { "RIGHT" }'),
  ]);
  assert.equal((await execute(output)).stdout, 'RIGHT\n');
  assert.deepEqual(output.resolved_files, ['main.hew', 'user/nav/nav.hew', 'user/nav/steps.hew']);
});

test('embedded stdlib directory peers compile and execute together', async () => {
  for (const imported of ['std.net.http.codec', 'std.net.http.codec.request']) {
    const code = String.raw`import ${imported} as codec;
fn main() {
  let response = codec.parse_response("HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok")
    .expect("valid response").expect("complete response");
  println(response.body());
}`;
    const single = JSON.parse(compiler.compileToSandboxBytecode(code, 'sandbox-vm-export'));
    const project = compile('main.hew', [source('main.hew', code)]);
    for (const output of [single, project]) {
      const {trace, stdout} = await execute(output);
      assert.equal(stdout, 'ok\n');
      assert.equal(trace.final_state.exit_code, 0);
    }
  }
});

test('project stdin advances and executions do not retain prior input', async () => {
  const output = compile('main.hew', [source('main.hew', 'import std.io; fn main() { for i in 0..2 { println(io.read_line().expect("read stdin") ?? "<none>"); } }')]);
  assert.equal((await execute(output, 'first\nsecond\n')).stdout, 'first\nsecond\n');
  assert.equal((await execute(output, 'third\nfourth\n')).stdout, 'third\nfourth\n');
});

test('imported errors retain source identity and subsequent projects cannot reuse missing files', () => {
  const main = source('mission.hew', 'import user.nav; fn main() { println(nav.go()); }');
  const library = source('user/nav.hew', '// 🐦\npub fn go() -> string { 42 }');
  const output = compile('mission.hew', [main, library]);
  assert.equal(output.bytecode, null);
  const diagnostic = output.diagnostics.find(d => d.severity === 'error');
  assert.equal(diagnostic.source_module, library.path);
  assert.equal(new TextDecoder().decode(new TextEncoder().encode(library.source).slice(diagnostic.start_offset, diagnostic.end_offset)).trim(), '42');
  const missing = compile('mission.hew', [main]);
  assert.equal(missing.bytecode, null);
  assert.ok(missing.diagnostics.some(d => d.kind === 'E_MODULE_NOT_FOUND'));
  assert.deepEqual(missing.resolved_files, ['mission.hew']);
});

test('a real imported trap is terminal and keeps its original execution', async () => {
  const output = compile('main.hew', [
    source('main.hew', 'import user.nav; fn main() { println(nav.divide(0)); }'),
    source('user/nav.hew', 'pub fn divide(n: i64) -> i64 { 10 / n }'),
  ]);
  const {trace, stdout} = await execute(output);
  assert.notEqual(trace.result, 'ok');
  assert.equal(stdout, '');
  assert.equal(trace.final_state.runtime_failures[0].trap_kind, 'divide_by_zero');
});

test('loose editor buffers retain relative imports rather than acquiring project package roots', async () => {
  const files = new Map([
    ['user/hew.toml', '[package]\nname = "user"\n'],
    ['user/nav.hew', 'import steps; pub fn go() -> string { steps.go() }'],
    ['user/steps.hew', 'pub fn go() -> string { "LEFT" }'],
  ]);
  const main = 'import user.nav; fn main() { println(nav.go()); }';
  const output = JSON.parse(compiler.compileToSandboxBytecode(main, 'sandbox-vm-export', files));
  assert.equal((await execute(output)).stdout, 'LEFT\n');
  files.set('user/nav.hew', 'import user.steps; pub fn go() -> string { steps.go() }');
  const rootedImport = JSON.parse(compiler.compileToSandboxBytecode(main, 'sandbox-vm-export', files));
  assert.equal(rootedImport.bytecode, null);
  assert.ok(rootedImport.diagnostics.some(d => d.kind === 'E_MODULE_NOT_FOUND'));
});

test('browser Test compiles embedded stdlib and executes each selected test', async () => {
  const output = JSON.parse(compiler.compileTestsToSandboxBytecode(`
import std.math;
#[test] fn passes() { assert(math.abs(-4) == 4); println("browser test passed"); }
#[test] fn fails() { assert(1 == 2); }
#[test] #[real_time] fn host_only() {}
`, 'playground.hew'));
  assert.deepEqual(output.diagnostics, []);
  assert.equal(output.tests.length, 3);
  const [passes, fails, hostOnly] = output.tests;
  assert.equal(passes.identity, 'playground.hew::passes');
  const options = wasmBridges;
  const passed = await runBytecode(passes.bytecode, options);
  assert.equal(passed.result, 'ok');
  assert.equal(passed.final_state.stdout.join(''), 'browser test passed\n');
  const failed = await runBytecode(fails.bytecode, options);
  assert.notEqual(failed.result, 'ok');
  assert.equal(failed.final_state.runtime_failures[0].assertion.left, '1');
  assert.equal(hostOnly.real_time, true);
  assert.equal(hostOnly.bytecode, null);
});

for (const format of ['json', 'yaml', 'toml']) {
  test(`${format} Value stdlib cases execute with the native format engine`, async () => {
    const source = readFileSync(new URL(`../../tests/hew/${format}_test.hew`, import.meta.url), 'utf8');
    const output = JSON.parse(compiler.compileTestsToSandboxBytecode(source, `${format}_test.hew`));
    assert.ok(!output.diagnostics.some(d => d.severity === 'error'), JSON.stringify(output.diagnostics));
    assert.ok(output.tests.length > 0);
    for (const selected of output.tests) {
      assert.ok(selected.bytecode, `${selected.identity}: ${JSON.stringify(selected.diagnostics)}`);
      const trace = await runBytecode(selected.bytecode, wasmBridges);
      assert.equal(trace.result, 'ok', `${selected.identity}: ${JSON.stringify(trace.final_state)}`);
    }
  });
}

// `c` holds `refs` copies of `b`, which holds `refs` copies of the `items`-element anchor `a`.
const yamlFanOut = (items, refs) =>
  `a: &a [${Array(items).fill('x').join(', ')}]\nb: &b [${Array(refs).fill('*a').join(', ')}]\nc: [${Array(refs).fill('*b').join(', ')}]\n`;

test('YAML Value Wasm parsing preserves native input guards', () => {
  const parse = text => JSON.parse(compiler.executeCodec(JSON.stringify({encoding_value: {format: 'Yaml', operation: 'parse', text}})));
  for (const [text, reason] of [
    ['a'.repeat(2 * 1024 * 1024), 'size limit'],
    [yamlFanOut(400, 400), 'alias expansion limit'],
  ]) assert.match(parse(text).error, new RegExp(reason));
  assert.ok(parse('title: "AT&T"\nurl: "https://example.com?a=1&b=2"').value);
});

test('JSON Value Wasm parsing refuses numbers beyond f64 and rounds underflow to zero', () => {
  const parse = (format, text) => JSON.parse(compiler.executeCodec(JSON.stringify({encoding_value: {format, operation: 'parse', text}})));
  for (const text of ['[1e400]', '[-1e400]', `[${'9'.repeat(400)}]`]) {
    assert.match(parse('Json', text).error, /out of range/, text);
  }
  assert.ok(parse('Toml', 'a = [1e400]').error);
  assert.ok(parse('Json', '[1e-400]').value);
});

test('JSON parsing errors and recovery execute in separate actors', async () => {
  const source = `
import std.encoding.json;
actor Parser {
    receive fn parse(text: string) -> string {
        match json.parse(text) {
            .Ok(_) => "",
            .Err(json.ParseError.Invalid(message)) => message,
            .Err(_) => panic("unexpected JSON parse error"),
        }
    }
}
fn main() {
    let first = spawn Parser;
    let second = spawn Parser;
    assert(first.parse("[").expect("first parse") == "EOF while parsing a list at line 1 column 1");
    assert(second.parse("null").expect("second parse") == "");
    assert(first.parse("null").expect("clear parse") == "");
}`;
  const output = JSON.parse(compiler.compileToSandboxBytecode(source, 'sandbox-vm-export'));
  assert.ok(output.bytecode, JSON.stringify(output.diagnostics));
  const trace = await runBytecode(output.bytecode, wasmBridges);
  assert.equal(trace.result, 'ok', JSON.stringify(trace.final_state));
});


test('flat postfix chains compile in WebAssembly and execute in the VM', async t => {
  const cases = [
    ['method chain', `fn main() { println(" x "${'.trim()'.repeat(1024)}); }`, 'x\n'],
    ['user method chain', `type Cell { value: i64; } impl Cell { fn keep(self) -> Cell { self } } fn main() { println(Cell { value: 7 }${'.keep()'.repeat(1024)}.value); }`, '7\n'],
    ['owned user method chain', `type Cell { value: string; } impl Cell { fn keep(self) -> Cell { self } fn take(consume self) -> Cell { self } } fn main() { println(Cell { value: "kept" }${'.keep().take()'.repeat(512)}.value); }`, 'kept\n'],
    ['coalesce chain', `fn main() { let missing: Option<i64> = .None; println(missing${' ?? missing'.repeat(512)} ?? 7); }`, '7\n'],
    ['owned postfix values', readFileSync('tests/core-acceptance/cases/postfix-chain-owned-values.hew', 'utf8'), 'cHAIN\n6\nMIDDLE\nG/0/1/2\nREFUSED\nbottom\nMISSING\nFOUND\n300\nTOP\nrabcdzz\naAbBtop\n'],
  ];
  for (const [name, code, expected] of cases) {
    await t.test(name, async () => {
      const output = compile('main.hew', [source('main.hew', code)]);
      const {trace, stdout} = await execute(output);
      assert.equal(stdout, expected);
      assert.equal(trace.final_state.exit_code, 0);
    });
  }
});

test('browser parsing bounds malformed long prefix and legacy path inputs', () => {
  const prefix = JSON.parse(compiler.format_source(`fn main() { let value = ${'- '.repeat(100_000)}1; }`));
  assert.equal(prefix.formatted, null);
  assert.ok(prefix.diagnostics.some(d => d.message.includes('maximum nesting depth exceeded')));
  const path = JSON.parse(compiler.format_source(`fn main() { x${'::x'.repeat(20_000)} }`));
  assert.equal(path.formatted, null);
  // One path is one mistake, however many separators it has.
  assert.ok(path.diagnostics.some(d => d.message.includes('not `::`')));
  assert.ok(path.diagnostics.length < 10);
  assert.ok(path.diagnostics.reduce((total, d) => total + d.message.length, 0) < 10_000);
});


test('computed collection keys preserve snapshots and fault cleanup', async t => {
  const cases = [
    ['collection-read-computed-argument', 'colour2\nreplaced\ntrue\nfalse\ncolour1\nabsent before insert\n5\ncolour3\nALPHA\nBETA\ntrue\n3\n', null],
    ['collection-read-computed-argument-fault', 'TEMPORARY\n1\nTEMPORARY\n', 'divide_by_zero'],
    ['call-field-argument-computed-fault', 'OLD\n', 'vector_bounds'],
  ];
  for (const [name, expected, trap] of cases) {
    await t.test(name, async () => {
      const code = readFileSync(`tests/core-acceptance/cases/${name}.hew`, 'utf8');
      const output = compile('main.hew', [source('main.hew', code)]);
      const {trace, stdout} = await execute(output);
      assert.equal(stdout, expected);
      if (trap) {
        assert.notEqual(trace.result, 'ok');
        assert.deepEqual(trace.final_state.runtime_failures.map(failure => failure.trap_kind), [trap]);
      } else {
        assert.equal(trace.result, 'ok');
        assert.equal(trace.final_state.exit_code, 0);
      }
    });
  }
});

test('unicode, crypto.hash, and net.url execute through the Wasm bridges', async () => {
  const unicodeSource = readFileSync('tests/core-acceptance/cases/string-indexed-unicode.hew', 'utf8');
  const unicodeOut = JSON.parse(compiler.compileToSandboxBytecode(unicodeSource, 'sandbox-vm-export'));
  const unicodeResult = await execute(unicodeOut);
  assert.equal(unicodeResult.trace.result, 'ok', JSON.stringify(unicodeResult.trace.final_state));
  assert.equal(unicodeResult.stdout, '222:407\n222:407\nindexed Unicode preserved\n');

  const cryptoAndUrl = `
    import std.crypto.hash;
    import std.net.url;
    fn main() {
      let digest = hash.sha256("hew".to_bytes());
      println(digest.len());
      let mac = hash.hmac_sha256("key".to_bytes(), "hew".to_bytes());
      println(mac.len());
      println(hash.constant_time_eq(digest, digest));
      let u = url.parse("https://example.com:8443/v1?q=1#frag").expect("valid url");
      println(u.scheme());
      println(u.host());
      let r = u.resolve("../v2").expect("resolved");
      println(r.to_string());
      r.close();
      u.close();
    }
  `;
  const compiled = JSON.parse(compiler.compileToSandboxBytecode(cryptoAndUrl, 'sandbox-vm-export'));
  const result = await execute(compiled);
  assert.equal(result.trace.result, 'ok', JSON.stringify(result.trace.final_state));
  assert.equal(result.stdout, '32\n32\ntrue\nhttps\nexample.com\nhttps://example.com:8443/v2\n');
});
