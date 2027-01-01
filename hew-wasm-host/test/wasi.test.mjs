import assert from 'node:assert/strict';
import { test } from 'node:test';
import { Worker } from 'node:worker_threads';
import { BudgetExceeded, createWasi, Exit, identity, run, runInWorker, RuntimeMismatch } from '../src/index.js';
import { stackCheck } from '../src/stack.js';

const ALL_RIGHTS = 0x1fffffffn;
const RIGHT_FD_READ = 1n << 1n;
const RIGHT_FD_TELL = 1n << 5n;
const RIGHT_FD_WRITE = 1n << 6n;
const RIGHT_PATH_OPEN = 1n << 13n;
const RIGHT_POLL_FD_READWRITE = 1n << 27n;

// A guest's view of the shim: calls go straight to the imports, with
// arguments laid out in a memory the test owns.
function guest(options) {
  const memory = new WebAssembly.Memory({ initial: 2 });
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
  const open = (path, oflags = 0, fdflags = 0, rightsBase = ALL_RIGHTS, rightsInheriting = ALL_RIGHTS) => {
    const [p, n] = put(path);
    const errno = call('path_open', 3, 0, p, n, oflags, rightsBase, rightsInheriting, fdflags, 0);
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
  const mkdir = (path) => {
    const [p, n] = put(path);
    return call('path_create_directory', 3, p, n);
  };
  const unlink = (path) => {
    const [p, n] = put(path);
    return call('path_unlink_file', 3, p, n);
  };
  const rename = (from, to) => {
    const [p1, n1] = put(from);
    const [p2, n2] = put(to);
    return call('path_rename', 3, p1, n1, 3, p2, n2);
  };
  const stat = (path) => {
    const [p, n] = put(path);
    const out = top;
    top += 72;
    const errno = call('path_filestat_get', 3, 0, p, n, out);
    return {
      errno,
      ino: view.getBigUint64(out + 8, true),
      type: view.getUint8(out + 16),
      size: view.getBigUint64(out + 32, true),
      mtime: view.getBigUint64(out + 48, true),
    };
  };
  return { wasi, view, bytes, call, open, write, read, put, iov, mkdir, unlink, rename, stat };
}

// Helpers for building tiny valid Wasm binaries for dynamic-linker and worker tests.
function leb(n) {
  const out = [];
  do {
    let b = n & 0x7f;
    n >>>= 7;
    if (n) b |= 0x80;
    out.push(b);
  } while (n);
  return out;
}
function sleb(n) {
  const out = [];
  while (true) {
    let b = n & 0x7f;
    n >>= 7;
    if ((n === 0 && (b & 0x40) === 0) || (n === -1 && (b & 0x40) !== 0)) {
      out.push(b);
      return out;
    }
    out.push(b | 0x80);
  }
}
function section(id, body) {
  return [id, ...leb(body.length), ...body];
}
function str(s) {
  const b = [...new TextEncoder().encode(s)];
  return [...leb(b.length), ...b];
}
function customSection(name, payloadBytes) {
  return section(0, [...str(name), ...payloadBytes]);
}
function identified(id) {
  return new Uint8Array([0, 0x61, 0x73, 0x6d, 1, 0, 0, 0, ...customSection('hew.runtime', new TextEncoder().encode(id))]);
}

test('the engine probe preserves legacy modules and the runtime cleanup reserve', () => {
  const memory = new WebAssembly.Memory({ initial: 1 });
  const runtime = {
    memory,
    hew_stack_check(slot, sp) {
      memory.grow(1);
      new DataView(memory.buffer).setUint32(slot, 1024, true);
      return Number(sp < 512);
    },
  };
  const module = (...sections) => new WebAssembly.Module(new Uint8Array([...identified('test'), ...sections.flat()]));
  const guard = (m) => stackCheck(runtime, m, () => false);
  const slot = 8;
  const limit = () => new DataView(memory.buffer).getUint32(slot, true);
  assert.equal(guard(module())(slot, 32000), 0);
  assert.equal(limit(), 1024);

  const checked = guard(module(customSection('hew.stack', [16, 0, 0, 0])));
  assert.equal(checked(slot, 32000), 0);
  const mark = limit();
  assert.ok(mark > 1024 && mark < 32000);
  assert.equal(checked(slot, 768), 0);
  assert.equal(limit(), mark);
  assert.equal(checked(slot, 400), 1);
  assert.equal(limit(), mark);

  const wide = guard(module(customSection('hew.stack', [0, 8, 0, 0])));
  assert.equal(wide(slot, 32000), 0);
  assert.ok(limit() > mark);
});

function buildFakeRuntime({ id, mallocReturn, dirtyMemory = false }) {
  // Exports: memory (1 page), __indirect_function_table (0..), __stack_pointer (mut i32),
  // malloc(i32)->i32, __wasm_call_ctors(), trigger_write() (writes "hi\n" via fd_write).
  // Imports: wasi_snapshot_preview1.fd_write(i32,i32,i32,i32)->i32
  const typeSec = section(1, [
    4,
    0x60, 4, 0x7f, 0x7f, 0x7f, 0x7f, 1, 0x7f, // 0: fd_write
    0x60, 1, 0x7f, 1, 0x7f,                   // 1: malloc(i32)->i32
    0x60, 0, 0,                               // 2: ()->()
    0x60, 1, 0x7f, 0,                         // 3: say(i32)->()
  ]);
  const importSec = section(2, [
    1,
    ...str('wasi_snapshot_preview1'), ...str('fd_write'), 0x00, 0,
  ]);
  const funcSec = section(3, [3, 1, 2, 3]); // funcs 1=malloc, 2=__wasm_call_ctors, 3=say
  const tableSec = section(4, [1, 0x70, 0x00, 0]);
  const memSec = section(5, [1, 0x00, 1]);
  const globalSec = section(6, [1, 0x7f, 1, 0x41, ...leb(4096), 0x0b]);
  const exportSec = section(7, [
    6,
    ...str('memory'), 0x02, 0,
    ...str('__indirect_function_table'), 0x01, 0,
    ...str('__stack_pointer'), 0x03, 0,
    ...str('malloc'), 0x00, 1,
    ...str('__wasm_call_ctors'), 0x00, 2,
    ...str('hew_say'), 0x00, 3,
  ]);
  // malloc body: optionally fill 16 bytes at mallocReturn with 0xaa, return mallocReturn
  const mallocBody = dirtyMemory
    ? [
        0,
        0x41, ...sleb(mallocReturn),
        0x41, ...sleb(0xaa),
        0x41, ...sleb(16),
        0xfc, 11, 0, // memory.fill
        0x41, ...sleb(mallocReturn),
        0x0b,
      ]
    : [0, 0x41, ...sleb(mallocReturn), 0x0b];
  // __wasm_call_ctors: nop
  const ctorsBody = [0, 0x0b];
  // hew_say(byte): store byte at 0, iov at 8 = (0, 1), call fd_write(1, 8, 1, 16), drop
  const sayBody = [
    0,
    0x41, 0, 0x20, 0, 0x3a, 0, 0,       // i32.store8 addr=0 val=local0
    0x41, 8, 0x41, 0, 0x36, 2, 0,       // i32.store addr=8 val=0
    0x41, 12, 0x41, 1, 0x36, 2, 0,      // i32.store addr=12 val=1
    0x41, 1, 0x41, 8, 0x41, 1, 0x41, 16, 0x10, 0, 0x1a,
    0x0b,
  ];
  const codeSec = section(10, [
    3,
    ...leb(mallocBody.length), ...mallocBody,
    ...leb(ctorsBody.length), ...ctorsBody,
    ...leb(sayBody.length), ...sayBody,
  ]);
  return new Uint8Array([
    0, 0x61, 0x73, 0x6d, 1, 0, 0, 0,
    ...typeSec, ...importSec, ...funcSec, ...tableSec, ...memSec, ...globalSec, ...exportSec, ...codeSec,
    ...customSection('hew.runtime', new TextEncoder().encode(id)),
  ]);
}
function buildSideModule({ id, memSize = 0, memAlign = 0, startBody, importSay = false }) {
  const types = importSay
    ? [2, 0x60, 0, 0, 0x60, 1, 0x7f, 0]
    : [1, 0x60, 0, 0];
  const typeSec = section(1, types);
  const imports = [
    [...str('env'), ...str('memory'), 0x02, 0x00, 1],
    [...str('env'), ...str('__memory_base'), 0x03, 0x7f, 0],
  ];
  if (importSay) imports.push([...str('env'), ...str('hew_say'), 0x00, 1]);
  const importSec = section(2, [imports.length, ...imports.flat()]);
  const funcSec = section(3, [1, 0]);
  const startIdx = importSay ? 1 : 0;
  const exportSec = section(7, [1, ...str('_start'), 0x00, startIdx]);
  const codeSec = section(10, [1, ...leb(startBody.length), ...startBody]);
  const memInfo = [...leb(memSize), ...leb(memAlign), ...leb(0), ...leb(0)];
  const dylinkPayload = [1, ...leb(memInfo.length), ...memInfo];
  return new Uint8Array([
    0, 0x61, 0x73, 0x6d, 1, 0, 0, 0,
    ...customSection('dylink.0', dylinkPayload),
    ...typeSec, ...importSec, ...funcSec, ...exportSec, ...codeSec,
    ...customSection('hew.runtime', new TextEncoder().encode(id)),
  ]);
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
  assert.equal(g.call('clock_time_get', 1, 0n, 0), 0);
  const before = g.view.getBigUint64(0, true);
  const sub = 2048;
  g.view.setUint8(sub + 8, 0);
  g.view.setUint32(sub + 16, 1, true);
  g.view.setBigUint64(sub + 24, 5_000_000_000n, true);
  g.view.setUint16(sub + 40, 0, true);
  assert.equal(g.call('poll_oneoff', sub, 4096, 1, 0), 0);
  assert.equal(g.view.getUint32(0, true), 1);
  g.call('clock_time_get', 1, 0n, 0);
  assert.ok(g.view.getBigUint64(0, true) - before >= 5_000_000_000n);
});

test('the same seed gives the same random bytes', () => {
  const draw = (seed) => {
    const g = guest({ seed });
    assert.equal(g.wasi.replayable, true);
    assert.equal(g.call('random_get', 0, 16), 0);
    return new Uint8Array(g.view.buffer.slice(0, 16));
  };
  assert.deepEqual(draw(7), draw(7));
  assert.notDeepEqual(draw(7), draw(8));
});

test('live: true reads host wall clock, draws chunked Web Crypto CSPRNG, and marks non-replayable', () => {
  assert.throws(() => createWasi({ live: true, seed: 42 }), TypeError);
  const g1 = guest({ live: true });
  const g2 = guest({ live: true });
  assert.equal(g1.wasi.replayable, false);

  const beforeMs = BigInt(Date.now());
  assert.equal(g1.call('clock_time_get', 0, 0n, 0), 0);
  const realtimeNs = g1.view.getBigUint64(0, true);
  const afterMs = BigInt(Date.now());
  assert.ok(
    realtimeNs >= beforeMs * 1_000_000n && realtimeNs <= (afterMs + 1000n) * 1_000_000n,
    'live CLOCK_REALTIME should reflect host Date.now()',
  );

  // CLOCK_MONOTONIC stays independent of CLOCK_REALTIME reads.
  assert.equal(g1.call('clock_time_get', 1, 0n, 0), 0);
  const mono = g1.view.getBigUint64(0, true);
  assert.ok(mono < 1_000_000n, 'monotonic clock stays virtual and independent');

  // Invalid clock IDs are refused.
  assert.equal(g1.call('clock_time_get', 99, 0n, 0), 28);
  assert.equal(g1.call('clock_res_get', 99, 0), 28);

  // A live absolute timer fires virtually without changing the host clock.
  g1.call('clock_time_get', 0, 0n, 0);
  const rtBefore = g1.view.getBigUint64(0, true);
  const targetRt = rtBefore + 60_000_000_000n;
  const sub = 2048;
  g1.view.setBigUint64(sub, 77n, true);
  g1.view.setUint8(sub + 8, 0);
  g1.view.setUint32(sub + 16, 0, true); // CLOCK_REALTIME
  g1.view.setBigUint64(sub + 24, targetRt, true);
  g1.view.setUint16(sub + 40, 1, true); // ABSTIME
  assert.equal(g1.call('poll_oneoff', sub, 4096, 1, 0), 0);
  assert.equal(g1.view.getUint32(0, true), 1);
  assert.equal(g1.view.getBigUint64(4096, true), 77n);
  g1.call('clock_time_get', 0, 0n, 0);
  assert.ok(g1.view.getBigUint64(0, true) <= BigInt(Date.now()) * 1_000_000n);

  // Two fresh live runs get distinct entropy, and >65536 bytes chunks cleanly.
  assert.equal(g1.call('random_get', 0, 70_000), 0);
  assert.equal(g2.call('random_get', 0, 70_000), 0);
  assert.notDeepEqual(g1.bytes.slice(0, 32), g2.bytes.slice(0, 32));
  assert.ok(g1.bytes.slice(65_536, 70_000).some((b) => b !== 0));
});

test('deterministic realtime and monotonic clocks stay independent', () => {
  const g = guest({});
  assert.equal(g.call('clock_time_get', 1, 0n, 0), 0);
  const mono0 = g.view.getBigUint64(0, true);
  for (let i = 0; i < 10; i++) assert.equal(g.call('clock_time_get', 0, 0n, 0), 0);
  assert.equal(g.call('clock_time_get', 1, 0n, 0), 0);
  const mono1 = g.view.getBigUint64(0, true);
  assert.equal(mono1 - mono0, 1_000n, 'realtime reads must not advance monotonic clock');
});

test('path_rename rejects ancestor cycles (including cross-fd) and dir-over-file, and allows self-rename', () => {
  const g = guest({ files: { 'd/sub/keep.txt': 'ok', 'f': 'file' } });
  assert.equal(g.rename('d', 'd/sub/inside'), 28, 'renaming dir under itself returns EINVAL');
  // Cross-descriptor cycle check: open d/sub and try renaming d into that fd as nested.
  const [openErr, subFd] = g.open('d/sub', 2, 0);
  assert.equal(openErr, 0);
  const [p1, n1] = g.put('d');
  const [p2, n2] = g.put('nested');
  assert.equal(g.call('path_rename', 3, p1, n1, subFd, p2, n2), 28, 'cross-fd ancestor cycle returns EINVAL');
  assert.equal(g.rename('d/.', 'e'), 28, 'renaming terminal dot returns EINVAL');
  assert.equal(g.rename('d', 'f'), 54, 'renaming dir over file returns ENOTDIR');
  assert.equal(g.rename('f', 'd'), 31, 'renaming file over dir returns EISDIR');
  assert.equal(g.rename('d', 'd'), 0, 'renaming non-empty dir onto itself is a no-op');
  const files = g.wasi.files();
  assert.equal(new TextDecoder().decode(files['d/sub/keep.txt']), 'ok');
  assert.equal(new TextDecoder().decode(files['f']), 'file');
});

test('O_TRUNC and sparse writes zero-fill intervening bytes instead of leaking stale data', () => {
  const g = guest({ files: { 'secret.txt': 'SECRET' } });
  const [errno, fd] = g.open('secret.txt', 8, 0); // O_TRUNC
  assert.equal(errno, 0);
  assert.equal(g.call('fd_seek', fd, 3n, 0, 0), 0);
  assert.equal(g.write(fd, '!'), 0);
  assert.deepEqual([...g.wasi.files()['secret.txt']], [0, 0, 0, 0x21]);
});

test('trailing slash, O_CREAT|O_DIRECTORY, fd rights, fd reuse, per-instance inodes, dir mtime and __proto__', () => {
  const g = guest({ files: JSON.parse('{"f":"keep","__proto__":"proto-data"}') });
  assert.equal(g.unlink('f/'), 54, 'trailing slash on regular file returns ENOTDIR');
  assert.equal(g.unlink('missing/'), 44, 'missing trailing-slash path returns ENOENT');
  assert.equal(g.open('missing/')[0], 44);
  assert.equal(g.mkdir('missing/.'), 44, 'mkdir with terminal dot under missing dir returns ENOENT');
  assert.equal(g.stat('missing').errno, 44);
  assert.equal(g.open('f/')[0], 54);
  assert.equal(g.open('newdir', 1 | 2)[0], 44, 'O_CREAT|O_DIRECTORY does not create a regular file');
  assert.equal(g.stat('newdir').errno, 44);

  // Rights enforcement: 0n rights refuses read/write/seek; read-only refuses write & O_TRUNC;
  // FD_TELL permits fd_seek(0, SEEK_CUR); parent rights govern O_CREAT / O_TRUNC / attenuation.
  const [e0, fd0] = g.open('f', 0, 0, 0n, 0n);
  assert.equal(e0, 0);
  assert.equal(g.write(fd0, 'x'), 76);
  assert.equal(g.call('fd_read', fd0, g.iov(2048, 4), 1, 0), 76);
  assert.equal(g.call('fd_seek', fd0, 0n, 0, 0), 76);
  assert.equal(g.call('fd_close', fd0), 0);

  const [eTell, fdTell] = g.open('f', 0, 0, RIGHT_FD_TELL, 0n);
  assert.equal(eTell, 0);
  assert.equal(g.call('fd_seek', fdTell, 0n, 1, 0), 0, 'SEEK_CUR 0 allowed with FD_TELL');
  assert.equal(g.call('fd_seek', fdTell, 1n, 0, 0), 76, 'SEEK_SET refused without FD_SEEK');
  assert.equal(g.call('fd_close', fdTell), 0);

  const [eDirRo, dirRo] = g.open('.', 2, 0, RIGHT_PATH_OPEN, RIGHT_FD_READ);
  assert.equal(eDirRo, 0);
  const [fp, fn] = g.put('f');
  assert.equal(g.call('path_open', dirRo, 0, fp, fn, 0, RIGHT_FD_WRITE, 0n, 0, 0), 76, 'cannot request ungranted rights');
  assert.equal(g.call('path_open', dirRo, 0, fp, fn, 1, RIGHT_FD_READ, 0n, 0, 0), 76, 'O_CREAT needs parent PATH_CREATE_FILE');
  assert.equal(g.call('path_open', dirRo, 0, fp, fn, 8, RIGHT_FD_READ, 0n, 0, 0), 76, 'O_TRUNC needs parent PATH_FILESTAT_SET_SIZE');
  assert.equal(g.call('fd_close', dirRo), 0);

  const [eRo, fdRo] = g.open('f', 0, 0, RIGHT_FD_READ, 0n);
  assert.equal(eRo, 0);
  assert.equal(g.write(fdRo, 'x'), 76);
  assert.equal(g.open('f', 8, 0, RIGHT_FD_READ, 0n)[0], 76, 'O_TRUNC requires write right');
  // poll_oneoff requires POLL_FD_READWRITE right.
  g.view.setBigUint64(4096, 55n, true);
  g.view.setUint8(4096 + 8, 1);
  g.view.setUint32(4096 + 16, fdRo, true);
  assert.equal(g.call('poll_oneoff', 4096, 4608, 1, 0), 0);
  assert.equal(g.view.getUint16(4608 + 8, true), 76, 'ENOTCAPABLE without POLL_FD_READWRITE');
  assert.equal(g.call('fd_close', fdRo), 0);

  // Stdio fdstat keeps SEEK/TELL rights so wasi-libc isatty() returns false.
  assert.equal(g.call('fd_fdstat_get', 1, 4096), 0);
  assert.notEqual(g.view.getBigUint64(4096 + 8, true) & RIGHT_FD_TELL, 0n);
  assert.notEqual(g.view.getBigUint64(4096 + 8, true) & RIGHT_POLL_FD_READWRITE, 0n);

  // Closed descriptors are reused instead of growing unboundedly.
  const [, firstFd] = g.open('f');
  assert.equal(g.call('fd_close', firstFd), 0);
  for (let i = 0; i < 20; i++) {
    const [, nextFd] = g.open('f');
    assert.equal(nextFd, firstFd);
    assert.equal(g.call('fd_close', nextFd), 0);
  }

  // New directories receive the current virtual time, not fixed EPOCH_NS.
  const sub = 4096;
  g.view.setUint8(sub + 8, 0);
  g.view.setUint32(sub + 16, 1, true);
  g.view.setBigUint64(sub + 24, 10_000_000_000n, true);
  g.view.setUint16(sub + 40, 0, true);
  assert.equal(g.call('poll_oneoff', sub, 4608, 1, 0), 0);
  assert.equal(g.mkdir('later'), 0);
  assert.equal(g.stat('later').mtime, 1_700_000_010_000_000_000n);

  // __proto__ is preserved as an own property without corrupting prototypes.
  const out = g.wasi.files();
  assert.equal(Object.hasOwn(out, '__proto__'), true);
  assert.equal(new TextDecoder().decode(out['__proto__']), 'proto-data');

  // Fresh instances start from identical inodes (no module-global counter).
  const a = guest({ files: { 'a.txt': 'x' } });
  const b = guest({ files: { 'a.txt': 'x' } });
  assert.equal(a.stat('a.txt').ino, b.stat('a.txt').ino);

  // Invalid host file keys fail closed.
  assert.throws(() => createWasi({ files: { '': 'bad' } }), RangeError);
  assert.throws(() => createWasi({ files: { 'a': '1', 'a/b': '2' } }), RangeError);
});

test('poll_oneoff emits only ready subscriptions and validates inputs', () => {
  const g = guest({});
  assert.equal(g.call('poll_oneoff', 2048, 4096, 0, 0), 28, 'count === 0 returns EINVAL');

  // Two timers: 5s (userdata 11) and 20s (userdata 22) -> only 5s fires.
  const inPtr = 2048;
  const outPtr = 4096;
  g.view.setBigUint64(inPtr, 11n, true);
  g.view.setUint8(inPtr + 8, 0);
  g.view.setUint32(inPtr + 16, 1, true);
  g.view.setBigUint64(inPtr + 24, 5_000_000_000n, true);
  g.view.setUint16(inPtr + 40, 0, true);

  g.view.setBigUint64(inPtr + 48, 22n, true);
  g.view.setUint8(inPtr + 48 + 8, 0);
  g.view.setUint32(inPtr + 48 + 16, 1, true);
  g.view.setBigUint64(inPtr + 48 + 24, 20_000_000_000n, true);
  g.view.setUint16(inPtr + 48 + 40, 0, true);

  assert.equal(g.call('poll_oneoff', inPtr, outPtr, 2, 0), 0);
  assert.equal(g.view.getUint32(0, true), 1);
  assert.equal(g.view.getBigUint64(outPtr, true), 11n);
  assert.equal(g.view.getUint16(outPtr + 8, true), 0);

  // Invalid fd subscription reports EBADF immediately without advancing a future timer.
  g.call('clock_time_get', 1, 0n, 0);
  const before = g.view.getBigUint64(0, true);
  g.view.setBigUint64(inPtr, 33n, true);
  g.view.setUint8(inPtr + 8, 1); // fd_read
  g.view.setUint32(inPtr + 16, 99, true); // invalid fd
  g.view.setBigUint64(inPtr + 48, 44n, true);
  g.view.setUint8(inPtr + 48 + 8, 0);
  g.view.setUint32(inPtr + 48 + 16, 1, true);
  g.view.setBigUint64(inPtr + 48 + 24, 10_000_000_000n, true);
  g.view.setUint16(inPtr + 48 + 40, 0, true);

  assert.equal(g.call('poll_oneoff', inPtr, outPtr, 2, 0), 0);
  assert.equal(g.view.getUint32(0, true), 1);
  assert.equal(g.view.getBigUint64(outPtr, true), 33n);
  assert.equal(g.view.getUint16(outPtr + 8, true), 8, 'EBADF on invalid fd');
  g.call('clock_time_get', 1, 0n, 0);
  assert.equal(g.view.getBigUint64(0, true) - before, 1_000n, 'future timer must not fire when fd is ready');
});

test('budgets stop the program at every WASI host call', () => {
  const expired = guest({ deadline: 0, files: { 'a.txt': 'x' } });
  assert.throws(() => expired.call('sched_yield'), BudgetExceeded);
  assert.throws(() => expired.call('random_get', 0, 16), BudgetExceeded);
  assert.throws(() => expired.call('args_sizes_get', 0, 4), BudgetExceeded);
  assert.throws(() => expired.stat('a.txt'), BudgetExceeded);
  assert.throws(() => expired.mkdir('dir'), BudgetExceeded);
  assert.throws(() => expired.unlink('a.txt'), BudgetExceeded);
  assert.throws(() => expired.call('proc_exit', 3), (e) => e instanceof Exit && e.code === 3);

  const g = guest({ maxOutputBytes: 4 });
  assert.throws(() => g.write(1, 'too long'), BudgetExceeded);
});

test('a program built for another runtime is refused before it runs', async () => {
  await assert.rejects(
    run({ runtime: identified('hew-runtime 1 aaaa'), program: identified('hew-runtime 1 bbbb') }),
    RuntimeMismatch,
  );
  // Duplicate identity sections are rejected, matching Rust side_module.rs.
  const dual = new Uint8Array([
    0, 0x61, 0x73, 0x6d, 1, 0, 0, 0,
    ...customSection('hew.runtime', new TextEncoder().encode('first')),
    ...customSection('hew.runtime', new TextEncoder().encode('second')),
  ]);
  assert.equal(identity(await WebAssembly.compile(dual)), null);
  await assert.rejects(
    run({ runtime: identified('second'), program: dual }),
    RuntimeMismatch,
  );
  await assert.rejects(
    run({ runtime: dual, program: identified('second') }),
    RuntimeMismatch,
  );
  // Empty identity sections are rejected consistently with Rust side_module.rs.
  const emptyId = identified('');
  assert.equal(identity(await WebAssembly.compile(emptyId)), null);
  await assert.rejects(
    run({ runtime: emptyId, program: emptyId }),
    RuntimeMismatch,
  );
  // Leading UTF-8 BOM is preserved (not stripped), matching Rust str::from_utf8.
  const bomPayload = new Uint8Array([0xef, 0xbb, 0xbf, ...new TextEncoder().encode('hew-runtime 1')]);
  const bomModule = new Uint8Array([
    0, 0x61, 0x73, 0x6d, 1, 0, 0, 0,
    ...customSection('hew.runtime', bomPayload),
  ]);
  assert.equal(identity(await WebAssembly.compile(bomModule)), '\uFEFFhew-runtime 1');
  await assert.rejects(
    run({ runtime: identified('hew-runtime 1'), program: bomModule }),
    RuntimeMismatch,
  );
});

const EXPECTED_PREVIEW1_SYSCALLS = [
  'args_get',
  'args_sizes_get',
  'clock_res_get',
  'clock_time_get',
  'environ_get',
  'environ_sizes_get',
  'fd_advise',
  'fd_allocate',
  'fd_close',
  'fd_datasync',
  'fd_fdstat_get',
  'fd_fdstat_set_flags',
  'fd_fdstat_set_rights',
  'fd_filestat_get',
  'fd_filestat_set_size',
  'fd_filestat_set_times',
  'fd_pread',
  'fd_prestat_dir_name',
  'fd_prestat_get',
  'fd_pwrite',
  'fd_read',
  'fd_readdir',
  'fd_renumber',
  'fd_seek',
  'fd_sync',
  'fd_tell',
  'fd_write',
  'path_create_directory',
  'path_filestat_get',
  'path_filestat_set_times',
  'path_link',
  'path_open',
  'path_readlink',
  'path_remove_directory',
  'path_rename',
  'path_symlink',
  'path_unlink_file',
  'poll_oneoff',
  'proc_exit',
  'proc_raise',
  'random_get',
  'sched_yield',
  'sock_accept',
  'sock_recv',
  'sock_send',
  'sock_shutdown',
];

test('wasi import table exposes all standard preview1 syscalls and fails closed on unknown imports', async () => {
  const g = guest({});
  assert.equal(Object.getPrototypeOf(g.wasi.imports), null);
  assert.deepEqual(Object.keys(g.wasi.imports).sort(), EXPECTED_PREVIEW1_SYSCALLS);
  // Unimplemented standard preview1 syscalls return ENOSYS and check deadlines.
  assert.equal(g.call('fd_tell', 1, 0), 52);
  assert.equal(g.call('sock_recv', 0, 0, 0, 0, 0, 0), 52);
  assert.equal(g.call('path_readlink', 3, 0, 0, 0, 0, 0), 52);
  const expired = guest({ deadline: 0 });
  assert.throws(() => expired.call('fd_tell', 1, 0), BudgetExceeded);
  assert.throws(() => expired.call('sock_shutdown', 0, 0), BudgetExceeded);
  // Unknown/misspelled WASI imports are absent and fail closed at instantiation.
  assert.equal(g.wasi.imports.fd_writ, undefined);
  assert.equal(g.wasi.imports.toString, undefined);
  const bogusImportModule = new Uint8Array([
    0, 0x61, 0x73, 0x6d, 1, 0, 0, 0,
    ...section(1, [1, 0x60, 0, 1, 0x7f]),
    ...section(2, [1, ...str('wasi_snapshot_preview1'), ...str('not_a_wasi_syscall'), 0x00, 0]),
  ]);
  await assert.rejects(
    WebAssembly.instantiate(bogusImportModule, { wasi_snapshot_preview1: g.wasi.imports }),
    WebAssembly.LinkError,
  );
});

test('dynamic linker rejects malloc() === 0, zero-initializes static memory, and isolates sink errors', async () => {
  const id = 'hew-runtime test 01';
  const oomRuntime = buildFakeRuntime({ id, mallocReturn: 0 });
  const programNeedingMem = buildSideModule({
    id,
    memSize: 16,
    memAlign: 2,
    startBody: [0, 0x0b],
  });
  await assert.rejects(
    run({ runtime: oomRuntime, program: programNeedingMem }),
    /allocation failed/,
  );

  // Dirty malloc memory must be zeroed before _start reads it.
  const dirtyRuntime = buildFakeRuntime({ id, mallocReturn: 256, dirtyMemory: true });
  // _start: load i32 at __memory_base (global 0); if non-zero, trap (unreachable).
  const checkZeroProgram = buildSideModule({
    id,
    memSize: 16,
    memAlign: 2,
    startBody: [
      0,
      0x23, 0,          // global.get $__memory_base
      0x28, 2, 0,       // i32.load
      0x04, 0x40,       // if
      0x00,             // unreachable
      0x0b,             // end
      0x0b,
    ],
  });
  const ok = await run({ runtime: dirtyRuntime, program: checkZeroProgram });
  assert.equal(ok.status, 'exited');
  assert.equal(ok.exitCode, 0);
  assert.equal(ok.replayable, true);

  // Only stack exhaustion becomes a Hew failure. Other traps stay traps.
  const trapProgram = buildSideModule({ id, startBody: [0, 0x00, 0x0b] });
  const trapped = await run({ runtime: dirtyRuntime, program: trapProgram });
  assert.equal(trapped.status, 'trapped');

  const recurseProgram = buildSideModule({ id, startBody: [0, 0x10, 0, 0x0b] });
  const recursion = { runtime: dirtyRuntime, program: recurseProgram };
  const stderr = [];
  const overflowed = await run({ ...recursion, stderr: (bytes) => stderr.push(bytes) });
  assert.equal(overflowed.status, 'exited');
  assert.equal(overflowed.exitCode, 1);
  assert.equal(overflowed.error, 'StackOverflow (215)');
  assert.equal(Buffer.concat(stderr).toString(), 'hew: failure: StackOverflow (215)\n');
  const limited = await run({ ...recursion, maxOutputBytes: 1 });
  assert.equal(limited.status, 'budget');
  assert.equal(limited.error, 'output budget exceeded');
  const sinkError = new RangeError('Maximum call stack size exceeded');
  const fail = () => { throw sinkError; };
  await assert.rejects(run({ ...recursion, stderr: fail }), (err) => err === sinkError);

  const sayProgram = buildSideModule({
    id,
    importSay: true,
    startBody: [0, 0x41, ...sleb(0x41), 0x10, 0, 0x0b], // hew_say('A')
  });
  await assert.rejects(
    run({
      runtime: dirtyRuntime,
      program: sayProgram,
      stdout: fail,
    }),
    (err) => err === sinkError,
  );

  // Live run marks replayable: false on RunResult.
  const liveRes = await run({
    runtime: dirtyRuntime,
    program: sayProgram,
    stdout: () => {},
    live: true,
  });
  assert.equal(liveRes.status, 'exited');
  assert.equal(liveRes.replayable, false);

  // Side-module constructor trap returns status: 'trapped' rather than rejecting.
  const ctorTrapProgram = new Uint8Array([
    0, 0x61, 0x73, 0x6d, 1, 0, 0, 0,
    ...customSection('dylink.0', [1, 4, 0, 0, 0, 0]),
    ...section(1, [1, 0x60, 0, 0]),
    ...section(3, [2, 0, 0]),
    ...section(7, [2, ...str('__wasm_call_ctors'), 0x00, 0, ...str('_start'), 0x00, 1]),
    ...section(10, [2, 3, 0, 0x00, 0x0b, 2, 0, 0x0b]),
    ...customSection('hew.runtime', new TextEncoder().encode(id)),
  ]);
  assert.equal((await run({ runtime: dirtyRuntime, program: ctorTrapProgram })).status, 'trapped');

  // Overflowing 5-byte LEB128 in dylink.0 is refused with RuntimeMismatch.
  const overflowDylink = new Uint8Array([
    0, 0x61, 0x73, 0x6d, 1, 0, 0, 0,
    ...customSection('dylink.0', [1, 8, 0x80, 0x80, 0x80, 0x80, 0x10, 0, 0, 0]),
    ...section(1, [1, 0x60, 0, 0]),
    ...section(3, [1, 0]),
    ...section(7, [1, ...str('_start'), 0x00, 0]),
    ...section(10, [1, 2, 0, 0x0b]),
    ...customSection('hew.runtime', new TextEncoder().encode(id)),
  ]);
  await assert.rejects(
    run({ runtime: dirtyRuntime, program: overflowDylink }),
    RuntimeMismatch,
  );
});

test('worker startup does not spend the guest time budget', async (t) => {
  const id = 'hew-runtime budget';
  const runtime = buildFakeRuntime({ id, mallocReturn: 256 });
  const program = buildSideModule({
    id,
    importSay: true,
    startBody: [0, 0x41, 42, 0x10, 0, 0x0b],
  });
  const worker = new Worker(new URL('../src/worker.js', import.meta.url));
  try {
    t.mock.timers.enable({ apis: ['setTimeout'] });
    const output = [];
    const { result } = runInWorker(worker, { runtime, program, timeLimitMs: 60000 }, {
      stdout(bytes) {
        output.push(...bytes);
        // The watchdog must now be armed, even without another guest call.
        t.mock.timers.runAll();
      },
    });
    // No worker messages have reached the parent yet.
    t.mock.timers.runAll();
    assert.equal((await result).status, 'budget');
    assert.deepEqual(output, [42]);
  } finally {
    await worker.terminate();
  }
});

// Two runs of programs that print one byte each. The first has no limit; the
// second has a one-minute limit and waits behind it.
async function queuedPair() {
  const id = 'hew-runtime queued';
  const runtime = await WebAssembly.compile(buildFakeRuntime({ id, mallocReturn: 256 }));
  const say = (ch) =>
    WebAssembly.compile(
      buildSideModule({ id, importSay: true, startBody: [0, 0x41, ...sleb(ch.charCodeAt(0)), 0x10, 0, 0x0b] }),
    );
  const [a, b] = await Promise.all([say('A'), say('B')]);
  return [
    { runtime, program: a },
    { runtime, program: b, timeLimitMs: 60_000 },
  ];
}

test('a queued run is not charged for the run ahead of it on the same thread', async (t) => {
  let now = 0;
  t.mock.method(performance, 'now', () => now);
  const [first, second] = await queuedPair();
  const results = await Promise.all([
    // Printing stands in for two minutes of guest work.
    run({ ...first, stdout: () => { now += 120_000; } }),
    run(second),
  ]);
  assert.deepEqual(results.map((r) => r.status), ['exited', 'exited']);
});

test('run can be passed straight to map', async () => {
  const pair = await queuedPair();
  const results = await Promise.all(pair.map(run));
  assert.deepEqual(results.map((r) => r.status), ['exited', 'exited']);
});

test("a queued worker run's time limit starts when the worker starts it", async (t) => {
  const [first, second] = await queuedPair();
  const worker = new Worker(new URL('queued-worker.mjs', import.meta.url));
  try {
    t.mock.timers.enable({ apis: ['setTimeout'] });
    const output = [];
    const ahead = runInWorker(worker, first, {
      stdout(bytes) {
        output.push(...bytes);
        // Fires the watchdog of every run the worker has reported as started.
        t.mock.timers.runAll();
      },
    });
    const queued = runInWorker(worker, second, { stdout: (bytes) => output.push(...bytes) });
    const results = await Promise.all([ahead.result, queued.result]);
    assert.deepEqual(results.map((r) => r.status), ['exited', 'exited']);
    assert.deepEqual(output, [0x41, 0x42]);
  } finally {
    await worker.terminate();
  }
});

test('runInWorker cleans up listeners on reuse, isolates stale cancel(), and preserves RuntimeMismatch', async () => {
  const id = 'hew-runtime worker 01';
  const runtime = await WebAssembly.compile(buildFakeRuntime({ id, mallocReturn: 256 }));
  const makeSay = (ch) =>
    WebAssembly.compile(
      buildSideModule({ id, importSay: true, startBody: [0, 0x41, ...sleb(ch.charCodeAt(0)), 0x10, 0, 0x0b] }),
    );
  const [progA, progB] = await Promise.all([makeSay('A'), makeSay('B')]);

  const worker = new Worker(new URL('../src/worker.js', import.meta.url));
  try {
    const out1 = [];
    const run1 = runInWorker(worker, { runtime, program: progA }, { stdout: (b) => out1.push(b[0]) });
    const res1 = await run1.result;
    assert.equal(res1.status, 'exited');
    assert.deepEqual(out1, [0x41]);
    assert.equal(worker.listenerCount('message'), 0);
    assert.equal(worker.listenerCount('error'), 0);
    assert.equal(worker.listenerCount('exit'), 0);

    // Calling stale cancel() after run 1 settled must not terminate the worker.
    run1.cancel();

    const out2 = [];
    const run2 = runInWorker(worker, { runtime, program: progB }, { stdout: (b) => out2.push(b[0]) });
    const res2 = await run2.result;
    assert.equal(res2.status, 'exited');
    assert.deepEqual(out1, [0x41], 'run 1 sink must not receive run 2 output');
    assert.deepEqual(out2, [0x42]);
    assert.equal(worker.listenerCount('message'), 0);

    // Worker-side RuntimeMismatch preserves its error class.
    const mismatch = runInWorker(worker, {
      runtime: await WebAssembly.compile(identified('hew-runtime 1 aaaa')),
      program: await WebAssembly.compile(identified('hew-runtime 1 bbbb')),
    });
    await assert.rejects(mismatch.result, RuntimeMismatch);
    assert.equal(worker.listenerCount('message'), 0);

    // Large valid timeLimitMs (2147483647) does not overflow setTimeout into immediate budget failure.
    const largeLimit = runInWorker(worker, { runtime, program: progA, timeLimitMs: 2_147_483_647 });
    assert.equal((await largeLimit.result).status, 'exited');

    // Sink exception rejects the worker result cleanly instead of escaping uncaught.
    const sinkFail = runInWorker(
      worker,
      { runtime, program: progA },
      {
        stdout: () => {
          throw new Error('worker sink boom');
        },
      },
    );
    await assert.rejects(sinkFail.result, /worker sink boom/);

    // Reusing a terminated worker rejects immediately instead of hanging.
    await assert.rejects(
      runInWorker(worker, { runtime, program: progA }).result,
      /terminated/,
    );
  } finally {
    await worker.terminate();
  }
});

test('what a page downloads stays within 16 KB brotli', async () => {
  const { readFileSync } = await import('node:fs');
  const { brotliCompressSync } = await import('node:zlib');
  const sources = ['index.js', 'net.js', 'stack.js', 'wasi.js', 'worker.js'].map((f) => readFileSync(new URL(`../src/${f}`, import.meta.url)));
  assert.ok(brotliCompressSync(Buffer.concat(sources)).length <= 16 * 1024);
});

test('a virtual monotonic sleep leaves the live wall clock on host time', () => {
  const g = guest({ live: true });
  const sub = 2048;
  const minute = 60_000_000_000n;
  g.view.setUint32(sub + 16, 1, true); // CLOCK_MONOTONIC
  g.view.setBigUint64(sub + 24, minute, true);
  assert.equal(g.call('poll_oneoff', sub, 4096, 1, 0), 0);
  assert.equal(g.view.getUint32(0, true), 1);
  assert.equal(g.call('clock_time_get', 1, 0n, 0), 0);
  assert.ok(g.view.getBigUint64(0, true) >= minute);
  const before = BigInt(Date.now());
  assert.equal(g.call('clock_time_get', 0, 0n, 0), 0);
  const wall = g.view.getBigUint64(0, true) / 1_000_000n;
  assert.ok(before <= wall && wall <= BigInt(Date.now()));
});

test('cancelling a shared browser worker settles every run before startup', { timeout: 2000 }, async () => {
  let terminations = 0;
  class BrowserWorker extends EventTarget {
    postMessage() {}
    terminate() { terminations++; }
  }
  const worker = new BrowserWorker();
  const first = runInWorker(worker, {});
  const queued = runInWorker(worker, { live: true, timeLimitMs: 1 });
  first.cancel();
  const results = await Promise.all([first.result, queued.result]);
  assert.deepEqual(results.map(r => r.status), ['cancelled', 'cancelled']);
  assert.deepEqual(results.map(r => r.replayable), [true, false]);
  queued.cancel();
  assert.equal(terminations, 1);
  await assert.rejects(runInWorker(worker, {}).result, /terminated/);
});

test('the runner names a file it cannot use, without a stack trace', async () => {
  const { spawnSync } = await import('node:child_process');
  const { fileURLToPath } = await import('node:url');
  const runner = fileURLToPath(new URL('../bin/hew-wasm-run.mjs', import.meta.url));
  const here = fileURLToPath(import.meta.url);
  for (const [path, message] of [
    ['missing.wasm', 'cannot read missing.wasm: ENOENT\n'],
    [here, `${here} is not a WebAssembly module: `],
  ]) {
    const { status, stderr } = spawnSync(process.execPath, [runner, '--runtime', path, path], { encoding: 'utf8' });
    assert.equal(status, 2);
    assert.ok(stderr.startsWith(message), stderr);
    assert.equal(stderr.trimEnd().split('\n').length, 1);
  }
});

test('aggregate maxFsBytes quota stops sparse multi-file growth and reclaims unlinked space', () => {
  const g = guest({ files: {}, maxFsBytes: 256 });
  const [e1, fd1] = g.open('a', 1); // O_CREAT
  assert.equal(e1, 0);
  g.view.setBigInt64(8, 200n, true);
  assert.equal(g.call('fd_seek', fd1, 200n, 0, 8), 0);
  assert.equal(g.write(fd1, 'a'), 0);

  const [e2, fd2] = g.open('b', 1);
  assert.equal(e2, 0);
  assert.equal(g.call('fd_seek', fd2, 200n, 0, 8), 0);
  // 201 + 201 > 256: refused with EFBIG (22) instead of OOMing the host.
  assert.equal(g.write(fd2, 'b'), 22);

  // Closing and unlinking 'a' reclaims its backing capacity.
  assert.equal(g.call('fd_close', fd1), 0);
  assert.equal(g.unlink('a'), 0);
  assert.equal(g.write(fd2, 'b'), 0);
});

test('fd_write rejects out-of-bounds iovecs with EFAULT and checks maxOutputBytes before copying', () => {
  let copies = 0;
  const g = guest({
    maxOutputBytes: 4,
    stdout: () => {
      copies++;
    },
  });
  const memLen = g.bytes.length;
  // OOB slice: ptr + len exceeds linear memory.
  assert.equal(g.call('fd_write', 1, g.iov(memLen - 2, 8), 1, 0), 21); // EFAULT
  assert.equal(copies, 0);

  // Budget check triggers before copying an oversized stdout iovec.
  const [p] = g.put('12345678');
  assert.throws(
    () => g.call('fd_write', 1, g.iov(p, 8), 1, 0),
    (err) => err instanceof BudgetExceeded && err.what === 'output',
  );
  assert.equal(copies, 0);
});

test('checkDeadline fires inside random_get, fd_write, fd_read, and fd_readdir loops', (t) => {
  let now = 0;
  t.mock.method(performance, 'now', () => now);
  // random_get advances time across chunks.
  {
    let calls = 0;
    t.mock.method(performance, 'now', () => {
      calls++;
      return calls > 2 ? 10 : 0;
    });
    const g = guest({ live: true, deadline: 5 });
    assert.throws(
      () => g.call('random_get', 1024, 100_000),
      (err) => err instanceof BudgetExceeded && err.what === 'time',
    );
  }
  // fd_write with multiple iovecs checks deadline inside the loop.
  {
    let calls = 0;
    t.mock.method(performance, 'now', () => {
      calls++;
      return calls > 2 ? 10 : 0;
    });
    const g = guest({ deadline: 5 });
    const [p, n] = g.put('hi');
    const list = 2048;
    for (let i = 0; i < 4; i++) {
      g.view.setUint32(list + i * 8, p, true);
      g.view.setUint32(list + i * 8 + 4, n, true);
    }
    assert.throws(
      () => g.call('fd_write', 1, list, 4, 0),
      (err) => err instanceof BudgetExceeded && err.what === 'time',
    );
  }
  // fd_read with multiple iovecs checks deadline inside the loop.
  {
    let calls = 0;
    t.mock.method(performance, 'now', () => {
      calls++;
      return calls > 2 ? 10 : 0;
    });
    const g = guest({ stdin: 'abcdefgh', deadline: 5 });
    const list = 2048;
    for (let i = 0; i < 4; i++) {
      g.view.setUint32(list + i * 8, 3000 + i * 4, true);
      g.view.setUint32(list + i * 8 + 4, 2, true);
    }
    assert.throws(
      () => g.call('fd_read', 0, list, 4, 0),
      (err) => err instanceof BudgetExceeded && err.what === 'time',
    );
  }
  // fd_readdir checks deadline inside its directory-entry loop.
  {
    let calls = 0;
    t.mock.method(performance, 'now', () => {
      calls++;
      return calls > 2 ? 10 : 0;
    });
    const g = guest({ files: { a: '1', b: '2', c: '3' }, deadline: 5 });
    assert.throws(
      () => g.call('fd_readdir', 3, 2048, 1024, 0n, 0),
      (err) => err instanceof BudgetExceeded && err.what === 'time',
    );
  }
  void now;
});

test('readTree builds a null-prototype map so __proto__ filenames cannot mutate prototypes', async () => {
  const { mkdtempSync, rmSync, writeFileSync } = await import('node:fs');
  const { join } = await import('node:path');
  const { tmpdir } = await import('node:os');
  const { readTree } = await import('../bin/hew-wasm-run.mjs');
  const dir = mkdtempSync(join(tmpdir(), 'hew-wasm-proto-'));
  try {
    writeFileSync(join(dir, '__proto__'), 'payload');
    writeFileSync(join(dir, 'normal.txt'), 'ok');
    const tree = readTree(dir);
    assert.equal(Object.getPrototypeOf(tree), null);
    assert.equal(Object.hasOwn(tree, '__proto__'), true);
    assert.deepEqual(Array.from(tree['__proto__']), Array.from(Buffer.from('payload')));
    assert.deepEqual(Array.from(tree['normal.txt']), Array.from(Buffer.from('ok')));
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
