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
  /** Read the rest of a fetch's body, one chunk for each ask. */
  const rest = async (id) => {
    let text = '';
    for (;;) {
      send({ type: 'read', id });
      const part = await next();
      if (part.type !== 'chunk') return [text, part.type, part.message];
      text += part.body;
    }
  };
  return { net, send, next, fetched, rest };
}

test('a program reaches its own listener by any loopback name', async () => {
  const { net, send, next, rest } = guest();
  assert.equal(net.imports.listen(80), 80);
  assert.equal(net.imports.listen(80), -3); // EADDRINUSE
  for (const host of ['localhost', '127.0.0.1', '127.8.8.8', '[::1]', 'app.localhost', '0.0.0.0']) {
    send({ type: 'fetch', id: 1, method: 'POST', url: `http://${host}/a?b#c`, headers: [['X', '1']] }, 'in');
    const { id, target, method, headers, body } = await next();
    assert.deepEqual([target, method, body], ['/a?b', 'POST', 'in']);
    assert.deepEqual(new Map(headers).get('host'), host);
    send({ type: 'respond', id, status: 201, content_type: 'text/plain' }, 'out');
    const reply = await next();
    assert.deepEqual([reply.type, reply.id, reply.status, reply.body], ['response', 1, 201, '']);
    assert.deepEqual(await rest(1), ['out', 'end', undefined]);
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
  assert.equal(reply.status, 203);
  assert.deepEqual(await open.rest(7), ['hi', 'end', undefined]);
  assert.deepEqual(calls, [['https://example.com/x', 'omit', 'no-referrer']]);
});

test('private addresses stay out of reach, however they are written', async () => {
  const { fetched } = guest({ outside: true, fetch: () => assert.fail('must not fetch') });
  for (const host of ['10.0.0.1', '192.168.1.1', '172.16.0.1', '169.254.169.254', '100.64.0.1', '0xc0a80101', '3232235777', '[fd00::1]', '[fe80::1]', '[::ffff:10.0.0.1]', '[64:ff9b::a00:1]', 'printer.local', 'printer.local.', 'router', 'x.home.arpa']) {
    const reply = await fetched(`http://${host}/`);
    assert.match(reply.message, /private address/, host);
  }
});

test('a request whose body comes in parts goes out once it is sent', async () => {
  const sent = [];
  const fetch = async (url, { method, body }) => {
    sent.push([url, method, Buffer.from(body).toString()]);
    return new Response('');
  };
  const { send, next } = guest({ outside: true, fetch });
  for (const id of [1, 2]) {
    send({ type: 'fetch', id, method: 'POST', url: `https://example.com/${id}`, headers: [], stream: true });
    send({ type: 'part', id }, 'in ');
    send({ type: 'part', id }, 'parts');
  }
  send({ type: 'cancel', id: 1 });
  assert.equal(await next(20n), null);
  assert.deepEqual(sent, []);
  send({ type: 'sent', id: 2 });
  assert.deepEqual(await next(), { type: 'response', id: 2, status: 200, headers: [['content-type', 'text/plain;charset=UTF-8']], body: '' });
  assert.deepEqual(sent, [['https://example.com/2', 'POST', 'in parts']]);
});

test('a body arrives as the program reads it, and stops when it does', async () => {
  let pulled = 0;
  let cancelled = false;
  const endless = new ReadableStream(
    {
      pull: (out) => out.enqueue(new Uint8Array([48 + pulled++])),
      cancel: () => (cancelled = true),
    },
    { highWaterMark: 0 },
  );
  const { fetched, send, next } = guest({ outside: true, fetch: async () => new Response(endless) });
  assert.equal((await fetched('https://example.com/')).type, 'response');
  assert.equal(pulled, 0);
  for (const chunk of ['0', '1']) {
    send({ type: 'read', id: 7 });
    assert.deepEqual(await next(), { type: 'chunk', id: 7, body: chunk });
  }
  assert.equal(await next(0n), null);
  assert.equal(pulled, 2);
  send({ type: 'cancel', id: 7 });
  assert.equal(await next(20n), null);
  assert.equal(cancelled, true);
});

test('a listener that goes breaks off the body it was sending', async () => {
  const { net, send, next, fetched, rest } = guest();
  net.imports.listen(80);
  const { id } = await fetched('http://localhost/');
  send({ type: 'respond', id, status: 200, stream: true });
  send({ type: 'chunk', id }, 'x');
  assert.equal((await next()).type, 'response');
  send({ type: 'read', id: 7 });
  assert.equal((await next()).body, 'x');
  send({ type: 'cancel_connections', port: 80 });
  assert.deepEqual(await rest(7), ['', 'failed', 'the server closed the connection']);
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
