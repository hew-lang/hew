"""Start an isolated Hew queue and two authenticated processors on loopback."""

import argparse
from contextlib import ExitStack
import hashlib
import http.client
import json
import os
from pathlib import Path
import queue
import shutil
import socket
import subprocess
import tempfile
import threading
import time

HERE = Path(__file__).resolve().parent
LABELS = HERE.parent / "labels"
HEW = os.environ.get("HEW_LIVE_COMPILER", "hew")
NODE = os.environ.get("HEW_LIVE_NODE", "hew-live-node")


def run(*args):
    return subprocess.check_output(args, text=True, timeout=180).strip()


def enrol(name):
    transport = ["--transport", "quic-mesh"]
    public = json.loads(
        run(HEW, "node", "identity", "--json", *transport, "--key", f"{name}.key")
    )
    run(
        HEW,
        "node",
        "admit",
        *transport,
        "--authority",
        "authority.key",
        "--credential",
        public["credential"],
        "--output",
        f"{name}.enrollment",
    )
    return public["node_id"]


def build(root, check, actor):
    transport = root / "transport"
    compiler = Path(shutil.which(HEW)).resolve()
    runtime = os.environ.get(
        "HEW_LIVE_RUNTIME", compiler.parent.parent / "lib/hew/libhew.so"
    )
    run(
        NODE,
        "prepare-transport",
        "--compiler",
        compiler,
        "--runtime",
        runtime,
        "--output",
        transport,
    )
    # The coordinator builds against the emitted interface alone.
    caller = root / "caller"
    caller.mkdir()
    for source in HERE.glob("*.hew"):
        shutil.copy(source, caller)
    for role in ("Control", "Processor"):
        contract = run(HEW, "wire", "emit", "--actor", role, transport / "node.hew")
        path = caller / f"{role.lower()}.hew"
        path.write_text(contract + "\n")
        if check:
            run(HEW, "wire", "check", transport / "node.hew", "--against", path)
    if check:
        run(HEW, "test", caller / "queue_test.hew")
        run(
            HEW,
            "build",
            "--emit-obj",
            "--export-c",
            "apply=filter_event_v1",
            LABELS / "local_filter.hew",
            "-o",
            root / "local.o",
        )
        run(
            NODE,
            "build",
            "--source",
            LABELS / "function_router.hew",
            "--output",
            root / "local.wasm",
        )
        run(HEW, "build", caller / "jobs.hew", "-o", root / "jobs")
        run(
            NODE,
            "build",
            "--source",
            LABELS / "actor_router.hew",
            "--output",
            "numbered.wasm",
        )
    run(HEW, "build", caller / "main.hew", "-o", root / "coordinator")
    source = LABELS / ("actor_router.hew" if actor else "function_router.hew")
    if check:
        # Only the test guest holds a reply after emitting a delivery.
        source = root / "guest" / "interrupt.hew"
        shutil.copytree(LABELS, source.parent)
        shutil.copy(HERE.parents[1] / "tests/fixtures/interrupt.hew", source)
    run(NODE, "build", "--source", source, "--output", root / "labels.wasm")
    return {"HEW_LIVE_NODE_MODULE": str(transport), "HEW_LIVE_RUNTIME": str(runtime)}


class Process:
    def __init__(self, cleanup, name, command, env, check):
        self.name = name
        self.lines = queue.Queue() if check or name == "hub" else None
        self.child = subprocess.Popen(
            command,
            env=env,
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True,
            start_new_session=True,
        )
        cleanup.callback(self.stop)
        self.reader = threading.Thread(target=self.read, daemon=True)
        self.reader.start()

    def read(self):
        for line in self.child.stdout:
            print(f"{self.name} {line.rstrip()}", flush=True)
            sink = self.lines
            if sink is not None:
                sink.put(line.rstrip())
        if self.lines is not None:
            self.lines.put(None)

    def expect(self, prefix):
        end = time.monotonic() + 95
        while True:
            try:
                line = self.lines.get(timeout=max(0, end - time.monotonic()))
            except queue.Empty:
                raise RuntimeError(
                    f"{self.name} timed out waiting for {prefix!r}"
                ) from None
            if line is None or line.startswith("refused "):
                raise RuntimeError(f"{self.name} failed before {prefix!r}: {line}")
            if line.startswith(prefix):
                return line

    def stop(self, *, crash=False):
        if self.child.poll() is not None:
            return
        if crash:
            self.child.kill()
        elif self.name == "hub":
            self.child.terminate()
        else:
            self.child.stdin.close()
        try:
            code = self.child.wait(timeout=75)
        except subprocess.TimeoutExpired:
            self.child.kill()
            self.child.wait()
            raise
        self.reader.join()
        if not crash and code:
            raise RuntimeError(f"{self.name} exited with {code}")


def request(port, method, path, expected, body=None):
    conn = http.client.HTTPConnection("127.0.0.1", port, timeout=10)
    try:
        conn.request(method, path, body=body)
        reply = conn.getresponse()
        data = reply.read()
        if reply.status != expected:
            raise RuntimeError(
                f"{path} returned {reply.status}, expected {expected}: {data!r}"
            )
        return data
    finally:
        conn.close()


def exercise_native(start, ids):
    def send(process, operation):
        process.child.stdin.write(operation + "\n")
        process.child.stdin.flush()

    caller = start("hub", ["./jobs", ids["B"], "local"])
    caller.expect("waiting for processor")
    node = start("B", [os.environ["HEW_LIVE_FILTER"], ids["hub"]])
    node.expect("processor started")
    caller.expect("deployment refused")
    caller.expect("awaiting installation")
    send(node, "install")
    node.expect("installed ")
    send(caller, "installed")
    caller.expect("awaiting retirement")
    if any(Path("local-cache").glob("*.wasm")):
        raise RuntimeError("native calls populated the portable cache")
    send(node, "retire")
    node.expect("retired")
    send(caller, "retired")
    caller.expect("portable fallback verified")
    if len(list(Path("local-cache").glob("*.wasm"))) != 1:
        raise RuntimeError("portable fallback did not cache exactly one component")
    if caller.child.wait(timeout=30):
        raise RuntimeError("native comparison failed during shutdown")
    node.stop()
    reference = Path("local.wasm").read_bytes()
    name = hashlib.sha256(reference).hexdigest() + ".wasm"
    if node.child.returncode or (Path("local-cache") / name).read_bytes() != reference:
        raise RuntimeError("portable fallback failed")


def exercise_jobs(start, worker, ids):
    # Simulate an interrupted write from a previous run. The actor is
    # entirely absent. A digest-only call must recover either kind of miss.
    root = Path("A-cache")
    jobs = root / "jobs" / hashlib.sha256(ids["hub"].encode()).hexdigest()
    jobs.mkdir(parents=True)
    digest = hashlib.sha256(Path("labels.wasm").read_bytes()).hexdigest()
    (jobs / f"{digest}.wasm").write_bytes(b"incomplete")
    caller = start("hub", ["./jobs", ids["A"]])
    caller.expect("waiting for processor")
    node = worker("A", jobs=True)
    caller.expect("deployment refused")
    caller.expect("isolated results verified")
    if caller.child.wait(timeout=30):
        raise RuntimeError("job caller failed during shutdown")
    node.stop()
    for line in iter(node.lines.get, None):
        if line.startswith("{"):
            raise RuntimeError(f"isolated job reached production: {line}")
    if node.child.returncode != 0:
        raise RuntimeError("processor did not drain")
    if (jobs / (hashlib.sha256(b"invalid").hexdigest() + ".wasm")).exists():
        raise RuntimeError("invalid component reached the cache")
    for module in ("numbered.wasm", "labels.wasm"):
        contents = Path(module).read_bytes()
        name = hashlib.sha256(contents).hexdigest() + ".wasm"
        if (jobs / name).read_bytes() != contents or (root / name).exists():
            raise RuntimeError("job cache is missing or shared with deployment")


def exercise(hub, worker, port, ids):
    def post(seq, label, target="", status=202):
        job = {"seq": seq, "label": label, "target": ids.get(target, target)}
        request(port, "POST", "/jobs", status, json.dumps(job).encode())

    def delivery(node, seq, body):
        actual = json.loads(node.expect("{"))
        expected = {
            "destination": f"{node.name}-job-{seq}",
            "event": "delivery",
            "body": body,
        }
        if actual != expected:
            raise RuntimeError(f"expected {expected}, got {actual}")

    digest = hashlib.sha256(Path("labels.wasm").read_bytes()).hexdigest()

    def ready(name, action):
        peer = ids[name]
        hub.expect(f"{action} {peer}")
        observed = hub.expect(f"ready {peer} ").split()
        if observed[3:] != ["1", digest]:
            raise RuntimeError(f"unexpected activation {observed}")
        return observed[2]

    request(port, "POST", "/jobs", 400, b"{")
    post(1, "duplicate", status=409)
    post(2, "x" * 1025, status=400)
    post(2, "x" * 4097, status=413)
    post(2, "wrong peer", "missing", 400)
    post(2, "  NORTH  ", "A")
    post(3, "  EAST  ", "B")
    post(4, " ", "A")
    post(5, "full", status=429)
    a = worker("A")
    ready("A", "uploaded")
    for seq, label in [(1, "west"), (2, "north")]:
        delivery(a, seq, label)
        hub.expect(f"delivered {seq} {ids['A']}")
    hub.expect(f"filtered 4 {ids['A']}")
    b = worker("B")
    first = ready("B", "uploaded")
    delivery(b, 3, "east")
    hub.expect(f"delivered 3 {ids['B']}")
    post(5, "south")
    selected = hub.expect("delivered 5 ").split()[2]
    delivery({ids["A"]: a, ids["B"]: b}[selected], 5, "south")

    b.stop()
    hub.expect(f"left {ids['B']}")
    post(6, " WEST ", "B")
    post(7, " WEST ", "A")
    delivery(a, 7, "west")
    hub.expect(f"delivered 7 {ids['A']}")
    b = worker("B")
    if ready("B", "cached") == first:
        raise RuntimeError("the rejoined processor kept its old node session")
    delivery(b, 6, "west")
    hub.expect(f"delivered 6 {ids['B']}")

    post(8, "interrupt", "B")
    delivery(b, 8, "interrupt")
    b.stop(crash=True)
    hub.expect(f"unknown 8 {ids['B']}")
    post(8, "interrupt", "B", 409)
    post(9, "west", "A")
    delivery(a, 9, "west")
    hub.expect(f"delivered 9 {ids['A']}")
    # Damage this run's cache after the worker has exited. A fresh upload
    # must validate before it can repair the entry and take the next job.
    cached = Path("B-cache") / f"{digest}.wasm"
    cached.write_bytes(b"incomplete")
    post(10, "  CAFÉ  ", "B")
    b = worker("B")
    ready("B", "uploaded")
    if hashlib.sha256(cached.read_bytes()).hexdigest() != digest:
        raise RuntimeError("the receiver did not repair its cached component")
    delivery(b, 10, "café")
    hub.expect(f"delivered 10 {ids['B']}")
    b.stop()
    hub.expect(f"left {ids['B']}")
    post(11, "pending", "B")
    expected = dict(
        queued=1, running=0, completed=9, uncertain=1, duplicates=2, late=0, cancelled=0
    )
    if json.loads(request(port, "GET", "/status", 200)) != expected:
        raise RuntimeError("unexpected job accounting before shutdown")
    hub.stop()
    hub.expect("cancelled 11")
    if json.loads(hub.expect("{")) != dict(expected, queued=0, cancelled=1):
        raise RuntimeError("unsettled jobs at shutdown")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument(
        "--check",
        action="store_true",
        help="exercise isolated jobs, overload, rejoin and process death",
    )
    mode.add_argument(
        "--actor",
        action="store_true",
        help="number labels separately on each processor",
    )
    args = parser.parse_args()
    with (
        tempfile.TemporaryDirectory(prefix="hew-processor-") as directory,
        ExitStack() as cleanup,
    ):
        root = Path(directory).resolve()
        cleanup.callback(os.chdir, Path.cwd())
        os.chdir(root)
        tools = build(root, args.check, args.actor)
        run(HEW, "node", "authority", "--key", "authority.key")
        ids = {name: enrol(name) for name in ("hub", "A", "B")}
        with socket.socket(socket.AF_INET, socket.SOCK_DGRAM) as sock:
            sock.bind(("127.0.0.1", 0))
            address = f"127.0.0.1:{sock.getsockname()[1]}"

        def start(name, command):
            hub = name == "hub"
            env = dict(
                os.environ,
                **tools,
                HEW_NODE_BIND=address if hub else "127.0.0.1:0",
                HEW_NODE_TRANSPORT="quic-mesh",
                HEW_NODE_KEY=f"{name}.key",
                HEW_NODE_CLUSTER=f"{name}.enrollment",
                HEW_FIRST_LABEL="  WEST  ",
                HEW_NODE_SEEDS=json.dumps([] if hub else [address]),
            )
            env.setdefault("HEW_WORKERS", "3")
            return Process(cleanup, name, command, env, args.check)

        def worker(name, *, jobs=False):
            return start(
                name,
                [
                    NODE,
                    "serve",
                    "--allow-jobs" if jobs else "--allow-peer",
                    ids["hub"],
                    "--cache",
                    f"{name}-cache",
                    "--destination-prefix",
                    f"{name}-",
                ],
            )

        if args.check:
            exercise_jobs(start, worker, ids)
            exercise_native(start, ids)
        hub = start("hub", [root / "coordinator", "labels.wasm", ids["A"], ids["B"]])
        port = int(hub.expect("listening ").split()[1])
        if args.check:
            exercise(hub, worker, port, ids)
        else:
            hub.lines = None
            worker("A")
            worker("B")
            print(
                f"POST http://127.0.0.1:{port}/jobs starting with sequence 2. Ctrl+C to drain.",
                flush=True,
            )
            try:
                if hub.child.wait():
                    raise RuntimeError("coordinator stopped unexpectedly")
            except KeyboardInterrupt:
                hub.stop()


if __name__ == "__main__":
    main()
