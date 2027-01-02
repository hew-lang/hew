// The network of one running program. Local addresses exist only here: they
// route to the program's own listeners. Everything else goes through `fetch`,
// so a program reaches what a script on the page could, without its cookies.

const EADDRINUSE = 3;
const ENOTSUP = 58;
const FIRST_FREE_PORT = 49152;
const MAX_TIMER_MS = 0x7fffffff;

// HTTP_ERR_* in runtime/hew-std/src/http/client.rs.
const INVALID_REQUEST = 1;
const CONNECT = 2;
const PROTOCOL = 4;

const NO_BYTES = new Uint8Array(0);
const encoder = new TextEncoder();
const decoder = new TextDecoder();

/** Whether this engine can pause a program while it waits for the network. */
export const supportsHttp = typeof WebAssembly.Suspending === "function";

/** Run `then` once the engine has delivered the messages that are due. */
const nextTask = (then) => {
  const { port1, port2 } = new MessageChannel();
  port1.onmessage = () => {
    port1.close();
    then();
  };
  port2.postMessage(0);
};

/** What a host without a network answers. */
export const noNet = {
  listen: () => -ENOTSUP,
  send: () => 0,
  wait: () => 0,
  take: () => 0,
};

// `new URL` has already turned every IPv4 spelling into dotted decimals.
const LOOPBACK = /^(localhost|.+\.localhost|127(\.\d+){3}|0\.0\.0\.0|\[::1?\])$/;
const PRIVATE_V4 =
  /^(0|10|127|192\.168|169\.254|172\.(1[6-9]|2\d|3[01])|100\.(6[4-9]|[7-9]\d|1[01]\d|12[0-7]))\./;
const PRIVATE_NAME = /^[^.]+$|\.(local|internal|home\.arpa)$/;

// Public IPv6 addresses are 2000::/3. The rest is local or wraps an IPv4 one.
const isPrivate = (host) =>
  host.startsWith("[")
    ? !/^\[[23]/.test(host)
    : PRIVATE_V4.test(host) || PRIVATE_NAME.test(host.replace(/\.$/, ""));

class Failure extends Error {
  constructor(kind, message) {
    super(message);
    this.kind = kind;
  }
}

const concat = (chunks) => {
  const all = new Uint8Array(chunks.reduce((sum, c) => sum + c.length, 0));
  let at = 0;
  for (const chunk of chunks) {
    all.set(chunk, at);
    at += chunk.length;
  }
  return all;
};

/**
 * `outside` admits requests that leave the page. `onListen(port, open)` reports
 * the program's listeners. `elapse(ms)` moves the guest's clock past a wait,
 * and `onWait(waiting)` brackets each one.
 */
export function createNet({ outside = false, onListen, onWait, elapse, fetch: go } = {}) {
  const listeners = new Set();
  const inbox = [];
  const exchanges = new Map();
  /** What each fetch in progress needs: its abort and, once it is answered, its body. */
  const fetches = new Map();
  /** The fetches whose bodies the program still sends. */
  const uploads = new Map();
  let nextExchange = 1;
  let taken = NO_BYTES;
  let wake = null;
  let memory;

  const deliver = (header, body = NO_BYTES) => {
    const head = encoder.encode(JSON.stringify(header));
    const frame = new Uint8Array(4 + head.length + body.length);
    new DataView(frame.buffer).setUint32(0, head.length, true);
    frame.set(head, 4);
    frame.set(body, 4 + head.length);
    inbox.push(frame);
    wake?.();
  };

  /**
   * Send a request to one of the program's own listeners. `onHead` gets the
   * status and headers as soon as they are known. With `onChunk`, the body
   * goes there as it arrives and the answer's own is empty.
   */
  const request = (
    { port, method = "GET", target = "/", headers = [], body = NO_BYTES },
    { onHead, onChunk, signal } = {},
  ) =>
    new Promise((resolve, reject) => {
      if (!listeners.has(port)) {
        return reject(
          new Failure(CONNECT, `nothing listens on port ${port} (connection refused)`),
        );
      }
      const bytes = typeof body === "string" ? encoder.encode(body) : body;
      const all = [...headers];
      const has = (name) => all.some(([key]) => key.toLowerCase() === name);
      if (!has("host")) all.push(["host", `localhost:${port}`]);
      if (!has("accept")) all.push(["accept", "*/*"]);
      if (bytes.length && !has("content-length")) {
        all.push(["content-length", String(bytes.length)]);
      }
      const id = nextExchange++;
      const answer = { port, method, resolve, reject, onHead, onChunk, chunks: [] };
      exchanges.set(id, answer);
      const leave = () => {
        if (exchanges.delete(id)) reject(new Failure(PROTOCOL, "the request was cancelled"));
      };
      if (signal?.aborted) return leave();
      signal?.addEventListener("abort", leave, { once: true });
      deliver({ type: "request", id, port, method, target, headers: all }, bytes);
    });

  const finish = (id) => {
    const exchange = exchanges.get(id);
    exchanges.delete(id);
    const { status, headers, chunks } = exchange;
    exchange.resolve({ status, headers, body: concat(chunks) });
  };

  /** The head of a listener's answer, and its body as a stream. */
  const local = (url, message, body, signal) =>
    new Promise((resolve, reject) => {
      let out;
      const stream = new ReadableStream({ start: (controller) => (out = controller) });
      request(
        {
          port: Number(url.port || 80),
          method: message.method,
          target: url.pathname + url.search,
          headers: [["host", url.host], ...message.headers],
          body,
        },
        {
          onHead: (head) => resolve({ ...head, body: stream }),
          onChunk: (chunk) => out.enqueue(chunk),
          signal,
        },
      ).then(
        () => out.close(),
        (error) => {
          out.error(error);
          reject(error);
        },
      );
    });

  const away = async (url, message, body, signal) => {
    const where = `${url.protocol}//${url.host}`;
    if (!outside || !go) {
      throw new Failure(CONNECT, `this page does not let programs reach ${where}`);
    }
    if (isPrivate(url.hostname)) {
      throw new Failure(CONNECT, `programs in a browser cannot reach the private address ${url.host}`);
    }
    let response;
    try {
      response = await go(url.href, {
        method: message.method,
        headers: message.headers,
        body: body.length ? body : undefined,
        credentials: "omit",
        referrerPolicy: "no-referrer",
        cache: "no-store",
        signal,
      });
    } catch (error) {
      throw new Failure(
        CONNECT,
        `the browser could not complete the request to ${where}: the site is unreachable or does not allow requests from other sites (CORS)`,
      );
    }
    if (url.protocol === "https:" && response.url?.startsWith("http:")) {
      throw new Failure(PROTOCOL, "refusing HTTPS to HTTP redirect downgrade");
    }
    return {
      status: response.status,
      headers: [...response.headers],
      body: response.body,
    };
  };

  const failed = (id, error) => {
    fetches.delete(id);
    deliver({
      type: "failed",
      id,
      kind: error.kind ?? PROTOCOL,
      message: String(error.message ?? error),
    });
  };

  const fetchFor = async (message, body) => {
    const abort = new AbortController();
    const open = { abort, reader: null };
    fetches.set(message.id, open);
    try {
      let url;
      try {
        url = new URL(message.url);
      } catch {
        throw new Failure(INVALID_REQUEST, `invalid URL \`${message.url}\``);
      }
      if (url.protocol !== "http:" && url.protocol !== "https:") {
        throw new Failure(INVALID_REQUEST, `URL scheme \`${url.protocol}\` is not allowed`);
      }
      const answer = LOOPBACK.test(url.hostname)
        ? await local(url, message, body, abort.signal)
        : await away(url, message, body, abort.signal);
      // The program may have given up while the answer was on its way.
      if (abort.signal.aborted) return;
      open.reader = (answer.body ?? new Blob().stream()).getReader();
      deliver({
        type: "response",
        id: message.id,
        status: answer.status,
        headers: answer.headers,
      });
    } catch (error) {
      failed(message.id, error);
    }
  };

  /** Deliver the next chunk of a fetch's body, or its end. */
  const readFor = async (id) => {
    const open = fetches.get(id);
    try {
      const { done, value: chunk } = await open.reader.read();
      if (!done) return deliver({ type: "chunk", id }, chunk);
      fetches.delete(id);
      deliver({ type: "end", id });
    } catch (error) {
      failed(
        id,
        error instanceof Failure
          ? error
          : new Failure(PROTOCOL, `failed to read response body: ${error.message ?? error}`),
      );
    }
  };

  const cancel = (id) => {
    uploads.delete(id);
    const open = fetches.get(id);
    fetches.delete(id);
    open?.abort.abort();
    open?.reader?.cancel().catch(() => {});
  };

  const receive = (message, body) => {
    const exchange = exchanges.get(message.id);
    switch (message.type) {
      case "fetch":
        if (message.stream) uploads.set(message.id, { message, parts: [] });
        else fetchFor(message, body);
        return;
      case "part":
        uploads.get(message.id)?.parts.push(body);
        return;
      case "sent": {
        // Browsers send a body as it is made only over HTTP/2, and not all do.
        const { message: start, parts } = uploads.get(message.id);
        uploads.delete(message.id);
        fetchFor(start, concat(parts));
        return;
      }
      case "cancel":
        cancel(message.id);
        return;
      case "read":
        readFor(message.id);
        return;
      case "close":
        listeners.delete(message.port);
        onListen?.(message.port, false);
        return;
      case "cancel_connections":
        for (const [id, open] of exchanges) {
          if (open.port !== message.port) continue;
          exchanges.delete(id);
          open.reject(new Failure(PROTOCOL, "the server closed the connection"));
        }
        return;
    }
    if (!exchange) return 0;
    if (message.type === "respond") {
      exchange.status = message.status;
      exchange.headers = [
        ...(message.content_type ? [["content-type", message.content_type]] : []),
        message.stream
          ? ["transfer-encoding", "chunked"]
          : ["content-length", String(body.length)],
        ["date", new Date().toUTCString()],
      ];
      exchange.onHead?.({ status: exchange.status, headers: exchange.headers });
    }
    if (message.type !== "end" && body.length && exchange.method !== "HEAD") {
      if (exchange.onChunk) exchange.onChunk(body);
      else exchange.chunks.push(body);
    }
    if (message.type === "end" || (message.type === "respond" && !message.stream)) {
      finish(message.id);
    }
    return 1;
  };

  const arrival = (timeoutMs) =>
    new Promise((resolve) => {
      let timer;
      wake = () => {
        wake = null;
        clearTimeout(timer);
        resolve();
      };
      // A timer would cost a busy program a millisecond or more each time.
      if (timeoutMs === 0) nextTask(() => wake?.());
      else if (timeoutMs > 0) {
        timer = setTimeout(wake, Math.min(timeoutMs, MAX_TIMER_MS));
      }
    });

  const next = () => {
    taken = inbox.shift() ?? NO_BYTES;
    return taken.length;
  };

  const wait = async (timeout) => {
    if (!inbox.length) {
      const from = performance.now();
      if (timeout) onWait?.(true);
      await arrival(Number(timeout));
      if (timeout) onWait?.(false);
      // A due timer must be due on the guest's clock too.
      const spent = performance.now() - from;
      elapse?.(inbox.length ? spent : Math.max(spent, Number(timeout)));
    }
    return next();
  };

  return {
    request,
    imports: {
      listen: (port) => {
        if (port === 0) {
          port = FIRST_FREE_PORT;
          while (listeners.has(port)) port++;
        }
        if (listeners.has(port)) return -EADDRINUSE;
        listeners.add(port);
        onListen?.(port, true);
        return port;
      },
      send: (at, length) => {
        const frame = new Uint8Array(memory.buffer, at >>> 0, length >>> 0).slice();
        const head = new DataView(frame.buffer).getUint32(0, true);
        return receive(
          JSON.parse(decoder.decode(frame.subarray(4, 4 + head))),
          frame.subarray(4 + head),
        );
      },
      wait: supportsHttp ? new WebAssembly.Suspending(wait) : wait,
      take: (at) => {
        new Uint8Array(memory.buffer, at >>> 0, taken.length).set(taken);
        return next();
      },
    },
    bind: (guest) => {
      memory = guest;
    },
    end: () => {
      for (const id of fetches.keys()) cancel(id);
      uploads.clear();
      for (const { reject } of exchanges.values()) {
        reject(new Failure(PROTOCOL, "the program ended before it answered"));
      }
      exchanges.clear();
      for (const port of listeners) onListen?.(port, false);
      listeners.clear();
    },
  };
}
