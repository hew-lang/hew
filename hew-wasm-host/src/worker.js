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

listen(async (envelope) => {
  const hasId = envelope && typeof envelope === "object" && "runId" in envelope;
  const runId = hasId ? envelope.runId : undefined;
  const options = hasId ? envelope.options : envelope;
  const tag = (payload) => (hasId ? { runId, ...payload } : payload);
  try {
    const result = await runWithStart(
      {
        ...options,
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
  }
});
