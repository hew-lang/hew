// The package's worker on a virtual clock, with both runs of a queued pair in
// hand before either reaches its guest.
import { parentPort } from 'node:worker_threads';

let now = 0;
performance.now = () => now;
// The first run's output stands in for two minutes of guest work.
const post = parentPort.postMessage.bind(parentPort);
parentPort.postMessage = (message, transfer) => {
  if (message.stdout?.[0] === 0x41) now += 120_000;
  post(message, transfer);
};

let release;
const bothReceived = new Promise((resolve) => {
  release = resolve;
});
const instantiate = WebAssembly.instantiate;
WebAssembly.instantiate = async (...args) => {
  await bothReceived;
  return instantiate(...args);
};

await import('../src/worker.js');
let received = 0;
parentPort.on('message', () => {
  if (++received === 2) release();
});
