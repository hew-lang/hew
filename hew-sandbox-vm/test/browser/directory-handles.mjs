// Run in a secure browser origin with the built compiler and VM modules.
// These are real OPFS entries; no virtual filesystem or picker is installed.
export async function runDirectoryHandleCases(compiler, vm, source) {
  const assert = (condition, message) => {
    if (!condition) throw new Error(message);
  };
  const compile = (source, files) => {
    const output = JSON.parse(
      compiler.compileToSandboxBytecode(source, "sandbox-vm-export", files),
    );
    assert(output.bytecode, JSON.stringify(output.diagnostics));
    return output.bytecode;
  };
  const package_ = compile(source);
  const storage = await navigator.storage.getDirectory();
  const name = `hew-directory-${crypto.randomUUID()}`;
  const base = await storage.getDirectoryHandle(name, { create: true });
  const root = await base.getDirectoryHandle("root", { create: true });
  const outside = await base.getDirectoryHandle("outside", { create: true });
  const put = async (directory, path, data) => {
    const file = await directory.getFileHandle(path, { create: true });
    const writer = await file.createWritable();
    await writer.write(data);
    await writer.close();
  };
  try {
    await put(outside, "value", "outside");
    const child = await root.getDirectoryHandle("child", { create: true });
    await child.getDirectoryHandle("nest", { create: true });
    await put(child, "value", "inside");
    const payload = Uint8Array.from(
      { length: 65536 },
      (_, index) => index % 251,
    );
    await put(root, "payload", payload);
    await put(root, "empty", new Uint8Array());
    const options = {
      directoryRoots: { read: root, write: root },
      stepBudget: 1000000,
    };
    const refused = await vm.runBytecode(package_);
    assert(
      refused.result === "sandbox_rejected",
      "absent host authority must reject before execution",
    );
    assert(
      refused.final_state.stdout.length === 0,
      "default-deny execution produced output",
    );
    const generator = await vm.runBytecode(package_, {
      ...options,
      env: { HEW_GENERATE_POLICY: "" },
    });
    assert(
      generator.result === "sandbox_rejected" &&
        generator.final_state.step_count === 0,
      "generator runs cannot inherit ordinary directory grants",
    );
    // Use different roots for the same name. A relative path must select
    // the root for the requested operation, including whole-file helpers.
    const output = await base.getDirectoryHandle("output", { create: true });
    await put(root, "item", "original");
    await put(output, "item", "replace a longer value");
    await put(output, "binary", "must be truncated");
    await put(output, "preserved", "untouched");
    const direct = compile(`import std.fs;
      fn main() {
        match fs.write("untouched", "forbidden", timeout: 0ns) {
            .Err(fs.IoError.TimedOut(_)) => {}
            _ => panic("expired write did not time out"),
        }
        match fs.open_write("preserved", timeout: 0ns) {
            .Err(fs.IoError.TimedOut(_)) => {}
            _ => panic("expired open did not time out"),
        }
        let handle = fs.open_read("item").expect("open item");
        match handle.read(timeout: 0ns) {
            .Err(fs.IoError.TimedOut(_)) => {}
            _ => panic("expired read did not time out"),
        }
        assert(handle.read().expect("first") == "original".to_bytes());
        assert(handle.read().expect("EOF").is_empty());
        handle.close();
        let writer = fs.open_write("item").expect("open output");
        writer.write("new".to_bytes()).expect("overwrite");
        writer.write(" α".to_bytes()).expect("append");
        writer.close();
        assert(fs.read("item").expect("input retained") == "original");
        match fs.read_bytes("missing") {
            .Err(fs.IoError.NotFound(code)) => assert(code == 0),
            _ => panic("missing browser file has no OS errno"),
        }
        assert(fs.read_bytes("empty").expect("empty after missing").is_empty());
        assert(fs.read("../outside/value").is_err());
        assert(fs.write("../outside/value", "escape").is_err());
        fs.write("text", "雪\\0🍁").expect("write text");
        fs.write_bytes("binary", b"A\\xffB").expect("write bytes");
      }`);
    for (const access of ["read", "write"]) {
      const denied = await vm.runBytecode(direct, {
        directoryRoots: { [access]: root },
      });
      const missing = access === "read" ? "write" : "read";
      assert(
        denied.result === "sandbox_rejected" &&
          denied.final_state.step_count === 0 &&
          denied.final_state.sandbox_rejections[0].capability ===
            `directoryRoots.${missing}`,
        `a ${access} grant cannot supply ${missing}`,
      );
    }
    const opened = await vm.runBytecode(direct, {
      directoryRoots: { read: root, write: output },
    });
    assert(
      opened.result === "ok" && opened.final_state.exit_code === 0,
      JSON.stringify(opened.final_state),
    );
    assert(
      !(await output.getFileHandle("untouched").then(
        () => true,
        (error) => {
          if (error.name !== "NotFoundError") throw error;
          return false;
        },
      )),
      "expired write created a file",
    );
    const read = async (directory, path) =>
      (await directory.getFileHandle(path)).getFile();
    assert(
      (await (await read(output, "preserved")).text()) === "untouched",
      "expired open truncated a file",
    );
    assert(
      (await (await read(root, "item")).text()) === "original",
      "input changed",
    );
    assert(
      (await (await read(output, "item")).text()) === "new α",
      "writer failed to truncate or advance its cursor",
    );
    assert(
      (await (await read(output, "text")).text()) === "雪\0🍁",
      "whole-file text write lost a byte",
    );
    const binary = await (await read(output, "binary")).arrayBuffer();
    assert(new Uint8Array(binary).join() === "65,255,66", "raw bytes changed");

    const shared = await checkSharedFileCases(
      compiler,
      compile,
      vm,
      root,
      put,
      assert,
    );
    const trace = await vm.runBytecode(package_, options);
    assert(trace.result === "ok", JSON.stringify(trace.final_state));
    assert(
      trace.final_state.stdout.join("") ===
        "closed cancelled root\nbrowser directory remains rooted\n",
      "unexpected source cleanup or result",
    );
    const copied = new Uint8Array(
      await (
        await (await root.getFileHandle("copied")).getFile()
      ).arrayBuffer(),
    );
    assert(
      copied.length === payload.length &&
        copied.every((value, i) => value === payload[i]),
      "source write did not reach real browser storage",
    );
    assert(
      (await (
        await (await outside.getFileHandle("value")).getFile()
      ).text()) === "outside",
      "outside-root entry changed",
    );
    const malformed = structuredClone(package_);
    const acquisition = malformed.functions
      .flatMap((fn) => fn.blocks)
      .find((block) => block.term.result_resource != null);
    delete acquisition.term.result_resource;
    const rejected = await vm.runBytecode(malformed, options);
    assert(
      rejected.result === "sandbox_rejected",
      "missing compiler owner slot must reject",
    );
    acquisition.term.result_resource = malformed.resources.findIndex(
      (resource) =>
        resource.kind === "nominal" &&
        resource.release === "hew_file_read_close",
    );
    const wrongOwner = await vm.runBytecode(malformed, options);
    assert(
      wrongOwner.result === "sandbox_rejected" &&
        wrongOwner.final_state.step_count === 0,
      "incompatible compiler owner release must reject before effects",
    );
    const invalidFile = structuredClone(package_);
    const fileOpen = invalidFile.functions
      .flatMap((fn) => fn.blocks)
      .map((block) => block.term)
      .find(
        (term) =>
          term.kind === "NativeIo" &&
          term.detail.operation === "DirectoryOpenReadFile",
      );
    assert(fileOpen, "directory file acquisition must suspend");
    fileOpen.detail.result_resource = invalidFile.resources.findIndex(
      (owner) =>
        owner.kind === "nominal" && owner.release === "hew_dir_read_close",
    );
    const invalidOpen = await vm.runBytecode(invalidFile, options);
    assert(
      invalidOpen.result === "sandbox_rejected" &&
        invalidOpen.final_state.step_count === 0,
      "a suspended file acquisition must verify its release before effects",
    );
    const paths = compile(`import std.path;
      fn main() {
        assert(path.is_dir("child"));
        assert(!path.is_dir("child/value"));
        assert(!path.is_file("child"));
        assert(!path.exists("missing"));
        assert(path.absolute("child/../value") == "/child/../value");
        let matches = path.glob("**/item-[αβ]?.txt").expect("recursive walk");
        assert(matches.len() == 2);
        let kept = matches.get(0);
        assert(matches.get(1) == "item-α1.txt");
        matches.close();
        assert(kept == "child/nest/item-β🌲.txt");
        let exact = path.glob("./child/../payload").expect("literal");
        assert(exact.get(0) == "./child/../payload");
        exact.close();
        assert(path.glob("[").is_err());
        println("paths matched");
      }`);
    await put(root, "item-α1.txt", "top");
    await put(await child.getDirectoryHandle("nest"), "item-β🌲.txt", "nested");
    const readOnly = { directoryRoots: { read: root } };
    const noMatcher = await vm.runBytecode(paths, readOnly);
    assert(
      noMatcher.result === "sandbox_rejected" &&
        noMatcher.final_state.sandbox_rejections[0].capability === "globBridge",
      "glob must require a matcher before running",
    );
    const inspected = await vm.runBytecode(paths, {
      ...vm.bridgesFromWasmModule(compiler),
      ...readOnly,
    });
    assert(
      inspected.result === "ok" &&
        inspected.final_state.stdout.join("") === "paths matched\n",
      JSON.stringify(inspected.final_state),
    );

    const retry = compile(`import std.stream;
      fn main() {
        let input = stream.open("payload").expect("open payload").take(2);
        let timed_out = scope within 2ms {
          let _ = input.recv();
          false
        } handle failure {
          match failure {
            .Deadline { message } => true,
            .Fault { message } => panic(message),
          }
        };
        assert(timed_out);
        let first = input.recv().expect("read after cancellation").expect("first chunk");
        let second = input.recv().expect("second chunk").expect("read second chunk");
        assert(first.len() == 4096 && second.len() == 4096);
        assert(first[0] == 0 && second[0] == 80);
        assert(input.recv().is_none());
        input.close();
        println("cursor recovered");
      }`);
    const retried = await vm.runBytecode(retry, {
      directoryRoots: { read: root },
    });
    assert(
      retried.result === "ok" &&
        retried.final_state.stdout.join("") === "cursor recovered\n",
      JSON.stringify(retried.final_state),
    );
    const cancellations = [];
    await put(root, "replacement", "original");
    for (const access of ["read", "write", "replacement"]) {
      const type = access === "read" ? "ReadDir" : "WriteDir";
      const operation =
        access === "read"
          ? 'let _ = root.directory.read("payload").expect("read");'
          : access === "write"
            ? 'root.directory.write("cancelled", "uncommitted".to_bytes()).expect("write");'
            : 'fs.write("replacement", "uncommitted").expect("replace");';
      const bytecode = compile(`import std.fs;
        #[resource] type Root { directory: fs.${type}; }
        impl Root { fn close(consume self) {
          let Root { directory } = self; directory.close(); println("cancelled ${access} root closed");
        } }
        fn main() {
          let root = Root { directory: fs.open_${access === "read" ? "read" : "write"}_dir(".").expect("root") };
          ${operation}
          println("unexpected host continuation");
        }`);
      let entered;
      let release;
      const started = new Promise((resolve) => {
        entered = resolve;
      });
      const gate = new Promise((resolve) => {
        release = resolve;
      });
      const controller = new AbortController();
      const prototype =
        access === "read"
          ? FileSystemFileHandle.prototype
          : FileSystemWritableFileStream.prototype;
      const method = access === "read" ? "getFile" : "write";
      const original = prototype[method];
      // The real host operation runs first; only delivery of its completion is
      // held. This exercises borrowed input retention, not a fake filesystem.
      prototype[method] = async function (...args) {
        const result = await original.apply(this, args);
        entered();
        await gate;
        return result;
      };
      let execution;
      try {
        execution = vm.runBytecode(bytecode, {
          ...options,
          signal: controller.signal,
        });
        let finished = false;
        execution.then(() => {
          finished = true;
        });
        await started;
        controller.abort();
        await Promise.resolve();
        assert(
          !finished,
          "cancellation released a still-borrowed host operation",
        );
        release();
        const cancelled = await execution;
        assert(
          cancelled.final_state.stdout.join("") ===
            `cancelled ${access} root closed\n`,
          JSON.stringify(cancelled.final_state),
        );
        assert(
          cancelled.result !== "ok",
          "cancelled operation unexpectedly succeeded",
        );
        cancellations.push(access);
      } finally {
        release();
        if (execution) await execution;
        prototype[method] = original;
      }
    }
    assert(
      (await (
        await (await root.getFileHandle("cancelled")).getFile()
      ).text()) === "",
      "cancelled writer published uncommitted data",
    );
    assert(
      (await (await read(root, "replacement")).text()) === "original",
      "cancelled replacement changed the original file",
    );
    const budget = await checkBudgetRetirement(
      compile,
      vm,
      options,
      root,
      assert,
    );
    return {
      budget,
      result: "passed",
      stdout: trace.final_state.stdout,
      bytes: copied.length,
      shared,
      noAuthority: refused.result,
      missingOwner: rejected.result,
      wrongOwner: wrongOwner.result,
      cancellations,
    };
  } finally {
    await storage.removeEntry(name, { recursive: true });
  }
}

// Run the same programs, binary inputs and expected outcomes as native
// and WASI acceptance. Read their manifests with the compiler's TOML codec.
async function checkSharedFileCases(compiler, compile, vm, root, put, assert) {
  const { runForResult } = vm;
  const bridges = vm.bridgesFromWasmModule(compiler);
  const load = async (relative) => {
    const response = await fetch(
      new URL(`../../../tests/core-acceptance/${relative}`, import.meta.url),
    );
    assert(response.ok, `missing acceptance input ${relative}`);
    return response;
  };
  const text = async (path) => (await load(path)).text();
  for (const name of [
    "empty",
    "invalid",
    "nul",
    "read",
    "capture-call",
    "capture-drop",
    "close",
    "collect",
    "fault-caller",
    "fault-capture",
    "fault-local",
    "fault-record",
    "record",
    "return",
    "scope",
  ]) {
    const path = `resource-${name}.bin`;
    const response = await load(`fixtures/file-resources/${path}`);
    await put(root, path, new Uint8Array(await response.arrayBuffer()));
  }
  const response = await fetch(
    new URL("./directory-cases.json", import.meta.url),
  );
  assert(response.ok, "missing browser directory cases");
  const { read, write, failures: faults } = await response.json();
  const failures = new Map(Object.entries(faults));
  function field([type, entries], key) {
    assert(type === "object", `expected table with ${key}`);
    const entry = entries.find(([name]) => name === key);
    assert(entry, `missing manifest field ${key}`);
    return entry[1];
  }
  const names = [...read, ...write, ...failures.keys()];
  for (const name of names) {
    const manifest = JSON.parse(
      compiler.executeCodec(
        JSON.stringify({
          encoding_value: {
            format: "Toml",
            operation: "parse",
            text: await text(`cases/${name}.toml`),
          },
        }),
      ),
    );
    const rows = field(manifest.value, "case")[1];
    assert(rows.length === 1 && field(rows[0], "id")[1] === name, name);
    const source = await text(field(rows[0], "source")[1]);
    const expected = field(rows[0], "expected");
    const files =
      name === "directory-capabilities-copy"
        ? new Map([
            [
              "worker.hew",
              await text("fixtures/construction-capabilities/worker.hew"),
            ],
          ])
        : undefined;
    const trace = await runForResult(compile(source, files), {
      ...bridges,
      directoryRoots: write.includes(name)
        ? { read: root, write: root }
        : { read: root },
      stepBudget: 10_000_000,
    });
    const final = trace.final_state;
    const fault = failures.get(name);
    const expectedExit = Number(field(expected, "exit")[1]);
    const statusMatches = fault
      ? expectedExit === 1 &&
        ["panic", "trap"].includes(trace.result) &&
        final.stderr.join("").includes(`failure: ${fault}`)
      : trace.result === "ok" && final.exit_code === expectedExit;
    assert(
      statusMatches && final.stdout.join("") === field(expected, "stdout")[1],
      `${name}: ${JSON.stringify(final)}`,
    );
  }
  return names.length;
}

async function checkBudgetRetirement(compile, vm, options, root, assert) {
  const { BrowserDirectories } =
    await import("../../dist/interpreter/v1/browser-directory.js");
  const { FrameScheduler } =
    await import("../../dist/interpreter/v1/scheduler.js");
  const bytecode = compile(`import std.fs;
    fn write_pending() -> i64 {
      let directory = fs.open_write_dir(".").expect("write root");
      directory.write("budget", "uncommitted".to_bytes()).expect("write");
      println("unexpected write continuation"); 1
    }
    fn acquire_pending() -> i64 {
      let directory = fs.open_read_dir(".").expect("read root");
      let child = directory.subdir("child").expect("child root");
      println("unexpected acquisition continuation"); child.read("value").expect("child").len()
    }
    fn exhaust_after_read() -> i64 {
      let directory = fs.open_read_dir(".").expect("read root");
      let _ = directory.read("empty").expect("read");
      while true {}
      0
    }
    fn main() { let _ = select {
        v from write_pending() => v,
        v from acquire_pending() => v,
        v from exhaust_after_read() => v,
    }; }
  `);
  let release;
  let enteredWrite;
  let enteredAcquisition;
  let retiring;
  const gate = new Promise((resolve) => {
    release = resolve;
  });
  const writing = new Promise((resolve) => {
    enteredWrite = resolve;
  });
  const acquiring = new Promise((resolve) => {
    enteredAcquisition = resolve;
  });
  const terminal = new Promise((resolve) => {
    retiring = resolve;
  });
  const originals = {
    write: FileSystemWritableFileStream.prototype.write,
    getFile: FileSystemFileHandle.prototype.getFile,
    getDirectory: FileSystemDirectoryHandle.prototype.getDirectoryHandle,
    retire: FrameScheduler.prototype.retireHost,
    call: BrowserDirectories.prototype.call,
  };
  const owners = new Set();
  const closes = new Map();
  FileSystemWritableFileStream.prototype.write = async function (...args) {
    const result = await originals.write.apply(this, args);
    enteredWrite();
    await gate;
    return result;
  };
  FileSystemDirectoryHandle.prototype.getDirectoryHandle = async function (
    name,
    ...args
  ) {
    const handle = await originals.getDirectory.call(this, name, ...args);
    if (name === "child") {
      enteredAcquisition();
      await gate;
    }
    return handle;
  };
  FileSystemFileHandle.prototype.getFile = async function (...args) {
    const file = await originals.getFile.apply(this, args);
    if (this.name === "empty") await Promise.all([writing, acquiring]);
    return file;
  };
  FrameScheduler.prototype.retireHost = function (...args) {
    retiring();
    return originals.retire.apply(this, args);
  };
  BrowserDirectories.prototype.call = function (operation, args, ...rest) {
    const result = originals.call.call(this, operation, args, ...rest);
    if (operation.action === "close")
      closes.set(args[0], (closes.get(args[0]) ?? 0) + 1);
    if (result instanceof Promise)
      void result.then((outcome) => {
        if (outcome.value.kind === "host_resource") owners.add(outcome.value);
      });
    return result;
  };
  let execution;
  try {
    execution = vm.runBytecode(bytecode, { ...options, stepBudget: 20000 });
    let finished = false;
    execution.then(() => {
      finished = true;
    });
    await terminal;
    assert(!finished, "budget exhaustion returned before host quiescence");
    release();
    const trace = await execution;
    assert(
      trace.result === "budget_exhausted",
      JSON.stringify(trace.final_state),
    );
    assert(
      trace.final_state.stdout.length === 0,
      "a retired host continuation executed source instructions",
    );
    assert(
      trace.final_state.budget_remaining === 0,
      "budget failure changed during host retirement",
    );
    assert(
      owners.size >= 6,
      "the budget oracle did not acquire its real directory/file owners",
    );
    assert(
      [...owners].every(
        (value) => value.owner.closed && closes.get(value) === 1,
      ),
      "terminal retirement did not close each selected owner exactly once",
    );
    assert(
      (await (await (await root.getFileHandle("budget")).getFile()).text()) ===
        "",
      "budget cancellation published uncommitted bytes",
    );
    return trace.result;
  } finally {
    release();
    if (execution) await execution;
    FileSystemWritableFileStream.prototype.write = originals.write;
    FileSystemFileHandle.prototype.getFile = originals.getFile;
    FileSystemDirectoryHandle.prototype.getDirectoryHandle =
      originals.getDirectory;
    FrameScheduler.prototype.retireHost = originals.retire;
    BrowserDirectories.prototype.call = originals.call;
  }
}
