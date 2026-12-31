import assert from "node:assert/strict";
import test from "node:test";
import { meterAllocations } from "../dist/interpreter/allocation.js";
import {
  bytesValue,
  cloneValue,
  mutableVector,
  releaseVector,
  sliceByteVector,
  stringValue,
  vectorItems,
} from "../dist/interpreter/values.js";
import { BrowserDirectories } from "../dist/interpreter/v1/browser-directory.js";
import { expandGlob } from "../dist/interpreter/v1/browser-glob.js";
import { authenticate } from "../dist/interpreter/v1/crypto.js";
import { executeEncoding } from "../dist/interpreter/v1/encoding-values.js";
import { Pipes } from "../dist/interpreter/v1/pipes.js";
import { resolveExtern, resolveRuntime } from "../dist/interpreter/v1/shims.js";

function withBudget(limit, fn) {
  let remaining = limit;
  meterAllocations({
    chargeAllocation(bytes) {
      remaining -= bytes;
      if (remaining < 0) {
        meterAllocations(undefined);
        const err = new Error("budget_exhausted");
        err.status = "budget_exhausted";
        throw err;
      }
    },
  });
  try {
    return fn(() => remaining);
  } finally {
    meterAllocations(undefined);
  }
}

test("sliceByteVector and BytesConcat charge allocation budget before allocating", () => {
  const large = bytesValue(new Uint8Array(64));
  assert.throws(
    () =>
      withBudget(16, () => {
        sliceByteVector(large, 0, 32);
      }),
    (err) => err.status === "budget_exhausted",
  );

  const concatShim = resolveRuntime({ family: "BytesConcat" }, []);
  assert.equal(concatShim.kind, "ordinary");
  assert.throws(
    () =>
      withBudget(16, () => {
        concatShim.shim({}, [large, large]);
      }),
    (err) => err.status === "budget_exhausted",
  );

  // Verify O(1) slice -> release original -> mutate -> slice preserves exact bytes.
  const buf = bytesValue([111, 107, 10, 0xe2, 0x82]);
  const tail = sliceByteVector(buf, 3, 5);
  releaseVector(buf);
  const appendShim = resolveRuntime({ family: "BytesAppend" }, []);
  assert.equal(appendShim.kind, "ordinary");
  const grown = appendShim.shim({}, [tail, bytesValue([0xac, 10])]);
  const euro = sliceByteVector(grown, 0, 3);
  assert.deepEqual(
    vectorItems(euro).map((b) => Number(b.value)),
    [0xe2, 0x82, 0xac],
  );
  // Also verify chained slicing without intermediate mutation.
  const nested = sliceByteVector(sliceByteVector(bytesValue([0, 1, 2, 3, 4]), 1, 5), 1, 3);
  assert.deepEqual(
    vectorItems(nested).map((b) => Number(b.value)),
    [2, 3],
  );
  // Ensure mutableVector preserves unique-owner materialization cleanly.
  mutableVector(nested);
  assert.deepEqual(
    vectorItems(sliceByteVector(nested, 0, 2)).map((b) => Number(b.value)),
    [2, 3],
  );
});

test("hew_regex_find_all, split, and proto setters charge global allocation budget", () => {
  const findAll = resolveExtern({ symbol: "hew_regex_find_all" });
  assert.equal(findAll.kind, "ordinary");
  const fakeRegex = {
    kind: "regex",
    source: ".",
    handle: {
      findAll: () => Array.from({ length: 100 }, () => "a"),
    },
  };
  assert.throws(
    () =>
      withBudget(64, () => {
        findAll.shim({ regexBridge: () => {} }, [fakeRegex, stringValue("x")]);
      }),
    (err) => err.status === "budget_exhausted",
  );

  const splitShim = resolveRuntime({ family: "StringSplit" }, []);
  assert.equal(splitShim.kind, "ordinary");
  const text = stringValue("x".repeat(200));
  assert.throws(
    () =>
      withBudget(64, () => {
        splitShim.shim({}, [text, stringValue("")]);
      }),
    (err) => err.status === "budget_exhausted",
  );

  const protoSetStr = resolveRuntime({ family: "ProtoSetString" }, []);
  assert.equal(protoSetStr.kind, "ordinary");
  const fakeMsg = {
    bytesAfterString: (_f, s) => BigInt(s.length + 16),
    setString: () => {},
  };
  const host = { messages: new Map([[1n, fakeMsg]]), protobufBridge: () => {} };
  assert.throws(
    () =>
      withBudget(16, () => {
        protoSetStr.shim(host, [
          { kind: "i64", value: 1n },
          { kind: "i64", value: 1n },
          stringValue("x".repeat(128)),
        ]);
      }),
    (err) => err.status === "budget_exhausted",
  );
});

test("hew_env_set charges allocation budget and enforces key/value caps", () => {
  const envSet = resolveExtern({ symbol: "hew_env_set" });
  assert.equal(envSet.kind, "ordinary");

  const env = new Map();
  assert.equal(
    envSet.shim({ env }, [stringValue("BIG"), stringValue("x".repeat(65 * 1024))]).value,
    -2n,
  );
  assert.equal(env.has("BIG"), false);

  for (let i = 0; i < 4096; i++) {
    assert.equal(
      envSet.shim({ env }, [stringValue(`K_${i}`), stringValue("v")]).value,
      0n,
    );
  }
  assert.equal(
    envSet.shim({ env }, [stringValue("OVERFLOW"), stringValue("v")]).value,
    -2n,
  );

  assert.throws(
    () =>
      withBudget(16, () => {
        envSet.shim({ env: new Map() }, [stringValue("A"), stringValue("B")]);
      }),
    (err) => err.status === "budget_exhausted",
  );
});

test("unbridged encoding operations charge allocation budget", () => {
  const root = executeEncoding({}, "Json", "ObjectNew", []);
  const big = executeEncoding({}, "Json", "FromString", [
    stringValue("z".repeat(512)),
  ]);
  executeEncoding({}, "Json", "ObjectSet", [root, stringValue("big"), big]);

  assert.throws(
    () =>
      withBudget(64, () => {
        cloneValue(root);
      }),
    (err) => err.status === "budget_exhausted",
  );
  assert.throws(
    () =>
      withBudget(64, () => {
        executeEncoding({}, "Json", "GetField", [root, stringValue("big")]);
      }),
    (err) => err.status === "budget_exhausted",
  );
  assert.throws(
    () =>
      withBudget(16, () => {
        executeEncoding({}, "Json", "ObjectKeys", [root]);
      }),
    (err) => err.status === "budget_exhausted",
  );
});

test("hew_stream_pair_is_valid validates live and freed channel handles", () => {
  const isValid = resolveExtern({ symbol: "hew_stream_pair_is_valid" });
  assert.equal(isValid.kind, "ordinary");
  const pipes = new Pipes();
  const host = { pipes };
  const pair = pipes.create("pair-1", 4);
  assert.deepEqual(isValid.shim(host, [pair]), { kind: "bool", value: true });
  pipes.freePair(pair);
  assert.deepEqual(isValid.shim(host, [pair]), { kind: "bool", value: false });
  assert.deepEqual(isValid.shim(host, [{ kind: "unit" }]), {
    kind: "bool",
    value: false,
  });
});

test("browser-directory checks file.size against budget before arrayBuffer()", async () => {
  const dirs = new BrowserDirectories(new Pipes(), {
    read: {
      kind: "directory",
      async getFileHandle() {
        return {
          kind: "file",
          async getFile() {
            return {
              size: 1024,
              slice() {
                throw new Error("arrayBuffer() should not be reached over budget");
              },
            };
          },
        };
      },
    },
  });
  await assert.rejects(
    async () => {
      await withBudget(64, () =>
        dirs.io("FileRead", [stringValue("secret.bin")], () => false),
      );
    },
    (err) => err.status === "budget_exhausted",
  );
});

test("browser-glob compares astral code points properly and enforces segment cap", async () => {
  const fakeRoot = {
    kind: "directory",
    async *values() {
      yield { kind: "file", name: "\uFFFD" };
      yield { kind: "file", name: "\u{1F600}" };
    },
  };
  const compile = () => ({ matches: () => true, free: () => {} });
  const sorted = await expandGlob(fakeRoot, "*", compile);
  // U+FFFD (65533) < U+1F600 (128512), whereas UTF-16 unit 0xFFFD > 0xD83D.
  assert.deepEqual(sorted, ["\uFFFD", "\u{1F600}"]);

  const deepPattern = Array.from({ length: 65 }, () => "a").join("/");
  await assert.rejects(
    () => expandGlob(fakeRoot, deepPattern, compile),
    /maximum segment depth/,
  );
});

test("crypto authenticate rejects out-of-safe-range i64 arguments", () => {
  assert.throws(
    () =>
      authenticate(
        () => "{}",
        "hew_jwt_sign",
        [{ kind: "i64", value: (1n << 53n) + 1n }],
        {},
      ),
    RangeError,
  );
});
