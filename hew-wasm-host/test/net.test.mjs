import assert from 'node:assert/strict';
import { test } from 'node:test';

// Without JSPI, the host's wait is the plain async function it wraps.
delete WebAssembly.Suspending;
const { createNet } = await import('../src/net.js');

// A program's side of the wire: frames go through a memory the test owns.
function guest(options) {
  const memory = new WebAssembly.Memory({ initial: 1 });
  const net = createNet(options);
  net.bind(memory);
  const send = (header, body = '') => {
    const head = Buffer.from(JSON.stringify(header));
    const frame = Buffer.concat([Buffer.alloc(4), head, Buffer.from(body)]);
    frame.writeUInt32LE(head.length);
    new Uint8Array(memory.buffer).set(frame);
    return net.imports.send(0, frame.length);
  };
  const arrived = [];
  const next = async (timeout = -1n) => {
    if (arrived.length) return arrived.shift();
    let length = await net.imports.wait(timeout);
    while (length) {
      const at = length;
      length = net.imports.take(0);
      const frame = Buffer.from(memory.buffer.slice(0, at));
      const head = frame.readUInt32LE();
      arrived.push({ ...JSON.parse(frame.subarray(4, 4 + head)), body: frame.subarray(4 + head).toString() });
    }
    return arrived.shift() ?? null;
  };
  const fetched = async (url, extra) => {
    send({ type: 'fetch', id: 7, method: 'GET', url, headers: [], ...extra });
    return next();
  };
  return { net, send, next, fetched };
}

test('a program reaches its own listener by any loopback name', async () => {
  const { net, send, next } = guest();
  assert.equal(net.imports.listen(80), 80);
  assert.equal(net.imports.listen(80), -3); // EADDRINUSE
  for (const host of ['localhost', '127.0.0.1', '127.8.8.8', '[::1]', 'app.localhost', '0.0.0.0']) {
    send({ type: 'fetch', id: 1, method: 'POST', url: `http://${host}/a?b#c`, headers: [['X', '1']] }, 'in');
    const { id, target, method, headers, body } = await next();
    assert.deepEqual([target, method, body], ['/a?b', 'POST', 'in']);
    assert.deepEqual(new Map(headers).get('host'), host);
    send({ type: 'respond', id, status: 201, content_type: 'text/plain' }, 'out');
    const reply = await next();
    assert.deepEqual([reply.type, reply.id, reply.status, reply.body], ['response', 1, 201, 'out']);
  }
});

test('outside requests need the page to allow them and carry no identity', async () => {
  const closed = guest({ fetch: () => assert.fail('must not fetch') });
  assert.match((await closed.fetched('https://example.com/')).message, /does not let programs reach https:\/\/example.com/);

  const calls = [];
  const open = guest({
    outside: true,
    fetch: async (url, init) => {
      calls.push([url, init.credentials, init.referrerPolicy]);
      return new Response('hi', { status: 203, headers: { a: 'b' } });
    },
  });
  const reply = await open.fetched('https://example.com/x');
  assert.deepEqual([reply.status, reply.body], [203, 'hi']);
  assert.deepEqual(calls, [['https://example.com/x', 'omit', 'no-referrer']]);
});

test('private addresses stay out of reach, however they are written', async () => {
  const { fetched } = guest({ outside: true, fetch: () => assert.fail('must not fetch') });
  for (const host of ['10.0.0.1', '192.168.1.1', '172.16.0.1', '169.254.169.254', '100.64.0.1', '0xc0a80101', '3232235777', '[fd00::1]', '[fe80::1]', '[::ffff:10.0.0.1]', '[64:ff9b::a00:1]', 'printer.local', 'printer.local.', 'router', 'x.home.arpa']) {
    const reply = await fetched(`http://${host}/`);
    assert.match(reply.message, /private address/, host);
  }
});

test('a body beyond 10 MiB fails with the limit', async () => {
  const { fetched } = guest({ outside: true, fetch: async () => new Response(new Uint8Array(10 * 1024 * 1024 + 1)) });
  const reply = await fetched('https://example.com/');
  assert.deepEqual([reply.type, reply.kind, reply.limit], ['failed', 5, 10 * 1024 * 1024]);
});

test('a request without an answer fails after 30 seconds, as it does natively', async (t) => {
  t.mock.timers.enable({ apis: ['setTimeout'] });
  const { fetched } = guest({
    outside: true,
    fetch: (_, { signal }) => new Promise((_, no) => signal.addEventListener('abort', () => no(signal.reason))),
  });
  const reply = fetched('https://example.com/');
  t.mock.timers.tick(29_999);
  t.mock.timers.tick(1);
  assert.deepEqual([(await reply).type, (await reply).kind], ['failed', 3]);
});

test('a redirect from HTTPS to HTTP is refused', async () => {
  const answer = Object.defineProperty(new Response('hi'), 'url', { value: 'http://example.com/' });
  const { fetched } = guest({ outside: true, fetch: async () => answer });
  assert.match((await fetched('https://example.com/')).message, /downgrade/);
});

test('a client that left stops a streamed response', async () => {
  const { net, send, next } = guest();
  net.imports.listen(80);
  const abort = new AbortController();
  const answer = net.request({ port: 80 }, { signal: abort.signal, onChunk: () => {} });
  const { id } = await next();
  assert.equal(send({ type: 'respond', id, status: 200, stream: true }), 1);
  assert.equal(send({ type: 'chunk', id }, 'x'), 1);
  abort.abort();
  await assert.rejects(answer, /cancelled/);
  assert.equal(send({ type: 'chunk', id }, 'x'), 0);
});

test('a wait ends at its timeout and reports the time spent', async () => {
  const waits = [];
  let spent = 0;
  const { next } = guest({ onWait: (waiting) => waits.push(waiting), elapse: (ms) => (spent += ms) });
  assert.equal(await next(0n), null);
  assert.equal(await next(20n), null);
  assert.deepEqual(waits, [true, false]);
  assert.ok(spent >= 20);
});
