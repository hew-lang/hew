// Worker entry: runs one program per message and streams its output back.
// The page stops a run by terminating the worker; see runInWorker.

import { run } from "./index.js";

const port = globalThis.WorkerGlobalScope
  ? globalThis
  : (await import("node:worker_threads")).parentPort;
const listen = (handler) =>
  port.addEventListener
    ? port.addEventListener("message", (event) => handler(event.data))
    : port.on("message", handler);

listen(async (options) => {
  try {
    const result = await run({
      ...options,
      stdout: (bytes) => port.postMessage({ stdout: bytes }, [bytes.buffer]),
      stderr: (bytes) => port.postMessage({ stderr: bytes }, [bytes.buffer]),
    });
    port.postMessage({ result });
  } catch (error) {
    port.postMessage({ failure: String(error?.message ?? error) });
  }
});
