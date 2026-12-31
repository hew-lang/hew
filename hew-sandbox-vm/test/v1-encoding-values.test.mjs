import assert from "node:assert/strict";
import test from "node:test";
import { cloneValue, stringValue } from "../dist/interpreter/values.js";
import { executeEncoding } from "../dist/interpreter/v1/encoding-values.js";
import {
  resolveRuntime,
  registrationRefusal,
} from "../dist/interpreter/v1/shims.js";

const int = (value) => ({ kind: "i64", value: BigInt(value) });
const float = (value) => ({ kind: "f64", value });
const call = (op, ...args) => executeEncoding({}, op, args);

test("value owners copy independently and insertion transfers only the child owner", () => {
  const original = call("ObjectNew");
  const child = call("FromU64", int((1n << 64n) - 1n));
  const retained = cloneValue(child);
  assert.equal(call("ObjectSet", original, stringValue("n"), child), original);
  assert.equal(child.value, null);
  const copy = cloneValue(original);
  call("ObjectSet", copy, stringValue("n"), call("FromInt", int(2)));
  const extracted = call("GetField", original, stringValue("n"));
  call("Free", original);
  assert.equal(call("GetU64", extracted).value, (1n << 64n) - 1n);
  assert.equal(call("GetU64", retained).value, (1n << 64n) - 1n);
  assert.equal(call("IntStatus", extracted).value, 0n);
  assert.equal(
    call("GetInt", call("GetField", copy, stringValue("n"))).value,
    2n,
  );
});

test("invalid handles differ from live null and rejected insertion consumes its child", () => {
  const liveNull = call("FromNull");
  const missing = call("GetField", call("ObjectNew"), stringValue("absent"));
  assert.equal(call("Type", liveNull).value, 0n);
  assert.equal(call("Type", missing).value, -1n);
  assert.equal(call("Eq", missing, missing).value, 0n);
  const child = call("ArrayNew");
  assert.equal(call("ArrayPush", liveNull, child), liveNull);
  assert.equal(child.value, null);
  assert.equal(call("Type", liveNull).value, 0n);
});

test("an array answers only for the indices it has", () => {
  const list = call("ArrayNew");
  call("ArrayPush", list, call("FromInt", int(1)));
  assert.equal(call("ArrayLen", list).value, 1n);
  assert.equal(call("GetInt", call("ArrayGet", list, int(0))).value, 1n);
  for (const index of [1, -1, 1n << 32n])
    assert.equal(
      call("Type", call("ArrayGet", list, int(index))).value,
      -1n,
      `${index}`,
    );
});

test("only text operations require the codec bridge", () => {
  const registration = (op) =>
    resolveRuntime({ family: "Encoding", detail: op }, []);
  for (const op of ["Parse", "Stringify"])
    assert.equal(
      registrationRefusal(registration(op), {}).capability,
      "codecBridge",
    );
  for (const op of ["ObjectNew", "GetU64", "FromNull"])
    assert.equal(registrationRefusal(registration(op), {}), null);
});

test("the format argument selects the codec and its message reaches the error slot", () => {
  const requests = [];
  let message = "";
  const host = {
    codecBridge: (request) => {
      requests.push(JSON.parse(request).encoding_value);
      return JSON.stringify({ error: "refused" });
    },
    encodingError: (next) => (message = next ?? message),
  };
  for (const code of [0, 1, 2]) {
    const parsed = executeEncoding(host, "Parse", [stringValue("x"), int(code)]);
    assert.equal(parsed.value, null);
  }
  executeEncoding(host, "Stringify", [call("FromNull"), int(2)]);
  assert.deepEqual(
    requests.map(({ operation, format }) => [operation, format]),
    [
      ["parse", "Json"],
      ["parse", "Yaml"],
      ["parse", "Toml"],
      ["stringify", "Toml"],
    ],
  );
  assert.equal(executeEncoding(host, "LastError", []).value, "refused");
});

test("floats keep NaN and the infinities and compare by IEEE", () => {
  const nan = call("FromFloat", float(NaN));
  assert.equal(call("Type", nan).value, 3n);
  assert.equal(call("Eq", nan, cloneValue(nan)).value, 0n);
  const infinity = call("FromFloat", float(Infinity));
  assert.equal(call("GetFloat", infinity).value, Infinity);
  assert.equal(call("Eq", infinity, cloneValue(infinity)).value, 1n);
  const zero = call("FromFloat", float(-0));
  assert.ok(Object.is(call("GetFloat", zero).value, -0));
  assert.equal(call("Eq", zero, call("FromInt", int(0))).value, 0n);
});
