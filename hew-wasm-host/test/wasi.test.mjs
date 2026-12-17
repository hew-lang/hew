import assert from 'node:assert/strict';
import { test } from 'node:test';
import { BudgetExceeded, createWasi, Exit, run, RuntimeMismatch } from '../src/index.js';

// A guest's view of the shim: calls go straight to the imports, with
// arguments laid out in a memory the test owns.
function guest(options) {
  const memory = new WebAssembly.Memory({ initial: 1 });
  const wasi = createWasi(options);
  wasi.bind(memory);
  const view = new DataView(memory.buffer);
  const bytes = new Uint8Array(memory.buffer);
  let top = 1024;
  const put = (data) => {
    const b = typeof data === 'string' ? new TextEncoder().encode(data) : data;
    const at = top;
    bytes.set(b, at);
    top += b.length + 8;
    return [at, b.length];
  };
  const iov = (ptr, len) => {
    const at = top;
    view.setUint32(at, ptr, true);
    view.setUint32(at + 4, len, true);
    top += 16;
    return at;
  };
  const call = (name, ...args) => wasi.imports[name](...args);
  const open = (path, oflags = 0, fdflags = 0) => {
    const [p, n] = put(path);
    const errno = call('path_open', 3, 0, p, n, oflags, 0n, 0n, fdflags, 0);
    return [errno, view.getUint32(0, true)];
  };
  const write = (fd, data) => {
    const [p, n] = put(data);
    return call('fd_write', fd, iov(p, n), 1, 0);
  };
  const read = (fd, len) => {
    const buf = top;
    top += len + 8;
    assert.equal(call('fd_read', fd, iov(buf, len), 1, 0), 0);
    return new TextDecoder().decode(bytes.slice(buf, buf + view.getUint32(0, true)));
  };
  return { wasi, view, call, open, write, read, put };
}

test('stdin is read once and then reports end of input', () => {
  const g = guest({ stdin: 'one\ntwo' });
  assert.equal(g.read(0, 4), 'one\n');
  assert.equal(g.read(0, 16), 'two');
  assert.equal(g.read(0, 16), '');
});

test('files live in memory and come back after the run', () => {
  const g = guest({ files: { 'in.txt': 'abc', 'sub/deep.txt': 'deep' } });
  let [errno, fd] = g.open('in.txt');
  assert.equal(errno, 0);
  assert.equal(g.read(fd, 8), 'abc');
  assert.equal(g.call('fd_seek', fd, 1n, 0, 0), 0);
  assert.equal(g.read(fd, 8), 'bc');
  [errno, fd] = g.open('sub/../out.txt', 1 | 8, 0);
  assert.equal(errno, 0);
  assert.equal(g.write(fd, 'hello'), 0);
  assert.equal(g.open('out.txt', 1 | 4)[0], 20, 'exclusive create of an existing file');
  assert.equal(g.open('missing.txt')[0], 44);
  assert.equal(g.open('../escape.txt', 1)[0], 76, 'no path leaves the preopen');
  const files = g.wasi.files();
  assert.equal(new TextDecoder().decode(files['out.txt']), 'hello');
  assert.deepEqual(Object.keys(files).sort(), ['in.txt', 'out.txt', 'sub/deep.txt']);
});

test('appending writes land at the end', () => {
  const g = guest({ files: { 'log.txt': 'a' } });
  const [, fd] = g.open('log.txt', 0, 1);
  g.write(fd, 'b');
  g.write(fd, 'c');
  assert.equal(new TextDecoder().decode(g.wasi.files()['log.txt']), 'abc');
});

test('without files there is no preopened directory', () => {
  const g = guest({});
  assert.equal(g.call('fd_prestat_get', 3, 0), 8);
});

test('a sleep moves the virtual clock to its deadline at once', () => {
  const g = guest({});
  g.call('clock_time_get', 1, 0n, 0);
  const before = g.view.getBigUint64(0, true);
  const sub = 2048;
  g.view.setUint8(sub + 8, 0);
  g.view.setBigUint64(sub + 24, 5_000_000_000n, true);
  g.view.setUint16(sub + 40, 0, true);
  assert.equal(g.call('poll_oneoff', sub, 4096, 1, 0), 0);
  g.call('clock_time_get', 1, 0n, 0);
  assert.ok(g.view.getBigUint64(0, true) - before >= 5_000_000_000n);
});

test('the same seed gives the same random bytes', () => {
  const draw = (seed) => {
    const g = guest({ seed });
    g.call('random_get', 0, 16);
    return new Uint8Array(g.view.buffer.slice(0, 16));
  };
  assert.deepEqual(draw(7), draw(7));
  assert.notDeepEqual(draw(7), draw(8));
});

test('budgets stop the program at its next host call', () => {
  assert.throws(() => guest({ deadline: 0 }).call('sched_yield'), BudgetExceeded);
  const g = guest({ maxOutputBytes: 4 });
  assert.throws(() => g.write(1, 'too long'), BudgetExceeded);
  assert.throws(() => g.call('proc_exit', 3), (e) => e instanceof Exit && e.code === 3);
});

// A module holding only a custom section.
function identified(identity) {
  const name = new TextEncoder().encode('hew.runtime');
  const payload = new TextEncoder().encode(identity);
  const body = [name.length, ...name, ...payload];
  return new Uint8Array([0, 0x61, 0x73, 0x6d, 1, 0, 0, 0, 0, body.length, ...body]);
}

test('a program built for another runtime is refused before it runs', async () => {
  await assert.rejects(
    run({ runtime: identified('hew-runtime 1 aaaa'), program: identified('hew-runtime 1 bbbb') }),
    RuntimeMismatch,
  );
});

test('what a page downloads stays within 10 KB brotli', async () => {
  const { readFileSync } = await import('node:fs');
  const { brotliCompressSync } = await import('node:zlib');
  const sources = ['index.js', 'wasi.js', 'worker.js'].map((f) => readFileSync(new URL(`../src/${f}`, import.meta.url)));
  assert.ok(brotliCompressSync(Buffer.concat(sources)).length <= 10 * 1024);
});
