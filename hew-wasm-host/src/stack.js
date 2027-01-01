// Pass depth as the receiver to reuse the same arguments.
const padding = Array(128).fill(0);
function probe() {
  return this <= 0 ? 0 : 1 + probe.apply(this - 1, padding);
}

export function stackCheck(runtime, program, isStackOverflow) {
  const [section] = WebAssembly.Module.customSections(program, "hew.stack");
  if (section?.byteLength !== 4) return runtime.hew_stack_check;
  const locals = new DataView(section).getUint32(0, true);
  // Each checked frame moves sp by at least 16.
  const weight = Math.max(0.5, Math.min(100, locals / 512));
  const shallow = 16 * Math.floor(64 / weight);
  const interval = Math.max(1, Math.floor(4 / Math.max(1, weight)));
  const reserve = Math.max(64, weight * 4);
  let mark;
  let linear;
  let remaining = 0;
  let unwinding = false;

  function fits(depth) {
    try {
      probe.call(depth);
      return true;
    } catch (error) {
      if (!isStackOverflow(error)) throw error;
      return false;
    }
  }

  return (slot, sp) => {
    if (mark === undefined || sp < linear) {
      const failed = runtime.hew_stack_check(slot, sp);
      const words = new Uint32Array(runtime.memory.buffer);
      linear = words[slot >>> 2];
      mark ??= sp - shallow;
      words[slot >>> 2] = Math.max(mark, linear);
      if (failed) return failed;
    }
    if (--remaining > 0) return 0;
    if (fits(reserve)) {
      unwinding = false;
      remaining = interval;
      return 0;
    }
    if (unwinding && fits(16)) return 0;
    unwinding = true;
    return 1;
  };
}
