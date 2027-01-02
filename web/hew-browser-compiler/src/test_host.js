// Keep the worker and compiled code warm. runInWorker instantiates a fresh
// runtime, program and filesystem for every call, including shrink attempts.
export class TestHost {
  constructor(options, project) {
    this.project = project;
    this.options = options;
  }

  async execute(program, ordinal, driver, timeLimitMs, property) {
    const { runtime, runInWorker, createWorker, signal, files } = this.options;
    signal?.throwIfAborted();
    const env = {
      HEW_TEST: String(ordinal),
      HEW_TEST_REPORT: ".hew-test/report.json",
      TMPDIR: ".",
      TMP: ".",
      TEMP: ".",
    };
    if (driver) env.HEW_DETERMINISTIC = driver;
    const input = { ...this.project, ...files };
    delete input[env.HEW_TEST_REPORT];
    if (property) input[".hew-test/property.cbor"] = property;
    else input[".hew-test/.keep"] = "";
    const decoder = new TextDecoder();
    let output = "";
    const write = (chunk) => {
      output += decoder.decode(chunk, { stream: true });
    };
    try {
      this.worker ??= createWorker();
      const { result, cancel } = runInWorker(
        this.worker,
        { runtime, program, env, files: input, timeLimitMs, live: !driver },
        { stdout: write, stderr: write },
      );
      signal?.addEventListener("abort", cancel, { once: true });
      try {
        if (signal?.aborted) cancel();
        const { status, exitCode, error, files } = await result;
        if (status === "budget" || status === "cancelled") this.close();
        return JSON.stringify({
          status,
          exitCode,
          error,
          output: output + decoder.decode(),
          report: new TextDecoder().decode(files?.[env.HEW_TEST_REPORT]),
        });
      } finally {
        signal?.removeEventListener("abort", cancel);
      }
    } catch (error) {
      this.close();
      return JSON.stringify({ status: "launch", error: String(error), output });
    } finally {
      signal?.throwIfAborted();
    }
  }

  get cancelled() {
    return this.options.signal?.aborted ?? false;
  }

  close() {
    this.worker?.terminate();
    this.worker = undefined;
  }
}
