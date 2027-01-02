// The built editor package through its JavaScript exports, after `make wasm`.
import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {readFileSync} from 'node:fs';
import test from 'node:test';

const pkg = new URL('../pkg/', import.meta.url);
const compiler = await import(new URL('hew_wasm.js', pkg));
compiler.initSync({module: readFileSync(new URL('hew_wasm_bg.wasm', pkg))});

test('import diagnostics use the supplied module and its UTF-8 byte offsets', () => {
  const entry = 'import stock.{balance};\nfn main() { println(balance()); }\n';
  const stock = '// café 東京\npub fn balance() -> i64 { "incorrect" }\n';
  const bytes = Buffer.from(stock);
  const files = new Map([['stock.hew', stock]]);
  const analysis = JSON.parse(compiler.analyze(entry, files));
  const checked = JSON.parse(compiler.type_check(entry, files));
  for (const output of [analysis, checked]) {
    const error = output.diagnostics.find(d => d.kind === 'E_TYPE_MISMATCH');
    assert.equal(error?.source_module, 'stock.hew');
    assert.equal(bytes.subarray(error.start_offset, error.end_offset).toString(), '"incorrect"');
    assert.equal(error.source_hash, createHash('sha256').update(bytes).digest('hex'));
  }
  files.set('stock.hew', 'pub fn balance() -> i64 { 8 }');
  assert.deepEqual(JSON.parse(compiler.type_check(entry, files)).diagnostics, []);
});

test('completion insertions type-check in the intended call context', () => {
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
  assert.deepEqual(JSON.parse(compiler.type_check(code)).diagnostics, []);
});

test('parsing bounds malformed long prefix and legacy path inputs', () => {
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
