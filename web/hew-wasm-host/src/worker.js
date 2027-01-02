// Worker entry: runs one program per message and streams its output back.
// The page stops a run by terminating the worker; see runInWorker.

import { runWithStart, RuntimeMismatch } from "./index.js";

const port = globalThis.WorkerGlobalScope
  ? globalThis
  : (await import("node:worker_threads")).parentPort;
const listen = (handler) =>
  port.addEventListener
    ? port.addEventListener("message", (event) => handler(event.data))
    : port.on("message", handler);

// The network of the run in progress, by run, and the requests to it.
const nets = new Map();
const asks = new Map();

const ask = async ({ runId, ask, request, stream }) => {
  const reply = (payload) => port.postMessage({ runId, ask, ...payload });
  const id = `${runId}/${ask}`;
  const abort = new AbortController();
  asks.set(id, abort);
  try {
    const net = nets.get(runId);
    if (!net) throw new Error("the program is not listening");
    const answer = await net.request(request, {
      signal: abort.signal,
      onHead: (head) => reply({ head }),
      onChunk: stream ? (chunk) => reply({ chunk }) : undefined,
    });
    reply({ answer });
  } catch (error) {
    reply({ refused: String(error?.message ?? error) });
  } finally {
    asks.delete(id);
  }
};

listen(async (envelope) => {
  if (envelope?.request) return ask(envelope);
  if (envelope?.leave) {
    return asks.get(`${envelope.runId}/${envelope.ask}`)?.abort();
  }
  const hasId = envelope && typeof envelope === "object" && "runId" in envelope;
  const runId = hasId ? envelope.runId : undefined;
  const options = hasId ? envelope.options : envelope;
  const tag = (payload) => (hasId ? { runId, ...payload } : payload);
  try {
    const result = await runWithStart(
      {
        ...options,
        onNet: (net) => nets.set(runId, net),
        onListen: (...listen) => port.postMessage(tag({ listen })),
        onWait: (waiting) => port.postMessage(tag({ waiting })),
        stdout: (bytes) =>
          port.postMessage(tag({ stdout: bytes }), [bytes.buffer]),
        stderr: (bytes) =>
          port.postMessage(tag({ stderr: bytes }), [bytes.buffer]),
      },
      () => {
        if (hasId && Number.isFinite(options?.timeLimitMs)) {
          port.postMessage(tag({ started: true }));
        }
      },
    );
    port.postMessage(tag({ result }));
  } catch (error) {
    port.postMessage(
      tag({
        failure: String(error?.message ?? error),
        errorKind:
          error instanceof RuntimeMismatch ? "RuntimeMismatch" : "Error",
      }),
    );
  } finally {
    nets.delete(runId);
  }
});
