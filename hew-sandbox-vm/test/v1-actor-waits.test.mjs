import assert from "node:assert/strict";
import test from "node:test";
import { ActorTurns } from "../dist/interpreter/v1/actor-waits.js";

/** Turns whose frames run only when a test says so. */
function fixture() {
  const scheduled = new Set();
  const turns = new ActorTurns((context) => scheduled.has(context));
  const faults = [];
  const frame = (actor, invoker = null) =>
    turns.context(`frame:${actor}`, actor, invoker);
  const handler = (actor) => {
    const context = frame(actor);
    turns.join(context);
    return context;
  };
  const park = (context, operation, targets, options = {}) =>
    turns.park(context, {
      operation,
      targets,
      producers: options.producers ?? [],
      ...(options.faultable !== false && {
        fail: (path) => faults.push([operation, ...path]),
      }),
    });
  const join = (context) => park(context, "join", [], { faultable: false });
  return { scheduled, turns, faults, frame, handler, park, join };
}

test("strict waits detect rings only when every select alternative is blocked", () => {
  const { turns, faults, handler, park } = fixture();
  const [a, b] = [handler("a"), handler("b")];
  park(a, "select", ["b", "outside"]);
  park(b, "ask", ["a"]);
  assert.deepEqual(faults, []);
  a.state = "running";
  park(a, "ask", ["b"]);
  assert.deepEqual(faults, [["ask", "a", "b", "a"]]);
  turns.end(a);
  turns.end(b);
});

test("readiness removes dependencies before another actor can park", () => {
  const { faults, handler, park } = fixture();
  const [a, b] = [handler("a"), handler("b")];
  park(a, "ask", ["b"]);
  a.state = "running";
  park(b, "ask", ["a"]);
  assert.deepEqual(faults, []);
});

test("replacement incarnations cannot close an earlier incarnation's ring", () => {
  const { faults, handler, park } = fixture();
  const first = {},
    second = {},
    replacement = {};
  const [a, b] = [handler(first), handler(second)];
  park(a, "ask", [second]);
  park(b, "ask", [replacement]);
  assert.deepEqual(faults, []);
});

test("a task outside the graph keeps its turn from being stuck", () => {
  const { turns, faults, handler, park, join } = fixture();
  const [a, looped, nap, b] = [
    handler("a"),
    handler("a"),
    handler("a"),
    handler("b"),
  ];
  park(looped, "ask", ["b"]);
  nap.state = "outside";
  join(a);
  park(b, "ask", ["a"]);
  assert.deepEqual(faults, []);
  turns.end(nap);
  assert.deepEqual(
    faults,
    [["ask", "a", "b", "a"]],
    "the end of the last task outside the graph reports the cycle",
  );
});

test("a turn depends on every call it forked", () => {
  for (const order of [
    [0, 1],
    [1, 0],
  ]) {
    const { turns, faults, handler, park, join } = fixture();
    const [a, b] = [handler("a"), handler("b")];
    const tasks = [handler("a"), handler("a")];
    const looped = tasks[order[0]],
      other = tasks[order[1]];
    park(looped, "ask", ["b"]);
    park(other, "ask", ["c"]);
    join(a);
    park(b, "ask", ["a"]);
    assert.deepEqual(faults, [], "c can still answer");
    other.state = "running";
    a.state = "running";
    turns.end(other);
    assert.deepEqual(faults, [], "the handler still runs");
    join(a);
    assert.deepEqual(faults, [["ask", "a", "b", "a"]]);
  }
});

test("an answered task waits on nothing while it is queued", () => {
  const { faults, handler, park, join } = fixture();
  const [a, task, b] = [handler("a"), handler("a"), handler("b")];
  park(task, "ask", ["b"]);
  join(a);
  task.state = "running";
  park(b, "ask", ["a"]);
  assert.deepEqual(faults, []);
});

test("a frame waits for the frames it invoked", () => {
  const { scheduled, faults, frame, handler, park } = fixture();
  const [a, b] = [handler("a"), handler("b")];
  const callback = frame("a", a);
  park(b, "ask", ["a"]);
  scheduled.add(a);
  park(callback, "ask", ["b"]);
  assert.deepEqual(faults, [], "the invoker still executes");
  scheduled.delete(a);
  callback.state = "running";
  park(callback, "ask", ["b"]);
  assert.deepEqual(faults, [["ask", "a", "b", "a"]]);
});

test("a construction waits for its actor and the frame that spawns it", () => {
  const { turns, faults, frame, handler, park } = fixture();
  const [a, c] = [handler("a"), handler("c")];
  const init = frame("b", a);
  turns.join(init);
  park(init, "ask", ["c"]);
  park(c, "ask", ["a"]);
  assert.deepEqual(faults, [["ask", "c", "a", "b", "c"]]);
  c.state = "running";
  park(c, "ask", ["b"]);
  assert.deepEqual(faults[1], ["ask", "c", "b", "c"]);
});

test("a selection reports for the producers it awaits", () => {
  const { turns, faults, handler, park } = fixture();
  const [a, b] = [handler("a"), handler("b")];
  const generator = turns.context("generator", "a", null);
  park(generator, "ask", ["b"]);
  park(a, "select", [], { producers: [generator] });
  assert.deepEqual(faults, []);
  park(b, "ask", ["a"]);
  assert.deepEqual(faults, [["ask", "b", "a", "b"]]);
  b.state = "running";
  park(b, "stop", ["a"], { faultable: false });
  assert.deepEqual(faults[1], ["select", "a", "b", "a"]);
});
