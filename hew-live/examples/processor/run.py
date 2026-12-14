"""Start an isolated Hew queue and two authenticated processors on loopback."""

import argparse
from contextlib import ExitStack
import hashlib
import http.client
import json
import os
from pathlib import Path
import queue
import re
import shutil
import signal
import socket
import subprocess
import tempfile
import threading
import time

HERE = Path(__file__).resolve().parent
LABELS = HERE.parent / "labels"


def executable(name):
    # Resolve relative tools before switching to the isolated project.
    found = shutil.which(name)
    return os.path.abspath(found) if found else name


HEW = executable(os.environ.get("HEW_LIVE_COMPILER", "hew"))
NODE = executable(os.environ.get("HEW_LIVE_NODE", "hew-live-node"))


def run(*args):
    return subprocess.check_output(args, text=True, timeout=180).strip()


def enrol(name, directory, resume):
    key = directory / f"{name}.key"
    bundle = directory / f"{name}.enrollment"
    if resume and not (key.is_file() and bundle.is_file()):
        raise RuntimeError(f"missing identity for {name}")
    public = json.loads(run(HEW, "node", "identity", "--json", "--key", key))
    if resume:
        return public["node_id"]
    run(
        HEW,
        "node",
        "admit",
        "--authority",
        directory / "authority.key",
        "--credential",
        public["credential"],
        "--output",
        bundle,
    )
    return public["node_id"]


def build_coordinator(contracts, output):
    """Build a caller from a provider's public interfaces in a fresh project."""
    with tempfile.TemporaryDirectory(prefix="hew-caller-") as scratch:
        project = Path(scratch)
        for module in ("control.hew", "processor.hew"):
            shutil.copyfile(contracts / module, project / module)
        for module in ("main.hew", "pool.hew", "portable.hew"):
            shutil.copyfile(HERE / module, project / module)
        subprocess.run(
            [HEW, "build", "main.hew", "-o", output.resolve()],
            cwd=project,
            check=True,
            timeout=180,
        )


def build(root, check, actor, jobs, *, resume=False):
    transport = root / "transport"
    compiler = Path(HEW).resolve()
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
    contracts = root / "contracts"
    contracts.mkdir()
    for role in ("Control", "Processor"):
        contract = run(HEW, "wire", "emit", "--actor", role, transport / "node.hew")
        path = contracts / f"{role.lower()}.hew"
        path.write_text(contract + "\n")
        if check:
            run(HEW, "wire", "check", transport / "node.hew", "--against", path)
    build_coordinator(contracts, root / "coordinator")
    if check:
        caller = root / "caller"
        caller.mkdir()
        for source in HERE.glob("*.hew"):
            shutil.copy(source, caller)
        for source in contracts.glob("*.hew"):
            shutil.copy(source, caller)
        run(HEW, "test", caller / "queue_test.hew")
        # A leftover object in the launch directory must not participate
        # in the operator's private native and portable build.
        (root / "local.o").write_bytes(b"stale object")
        run(HEW, "build", caller / "jobs.hew", "-o", root / "jobs")
        run(root / "jobs", "checkpoint")
        run(root / "jobs", "reopen")
    if check or jobs == []:
        run(
            NODE,
            "build",
            "--source",
            LABELS / "actor_router.hew",
            "--output",
            "numbered.wasm",
        )
    source = LABELS / ("actor_router.hew" if actor else "function_router.hew")
    if check:
        # Only the test guest holds a reply after emitting a delivery.
        source = root / "guest" / "interrupt.hew"
        shutil.copytree(LABELS, source.parent)
        shutil.copy(HERE.parents[1] / "tests/fixtures/interrupt.hew", source)
    if not jobs and not resume:
        run(NODE, "build", "--source", source, "--output", root / "labels.wasm")
    return {"HEW_LIVE_NODE_MODULE": str(transport), "HEW_LIVE_RUNTIME": str(runtime)}


class Process:
    def __init__(self, cleanup, name, command, env, check):
        self.name = name
        self.lines = queue.Queue() if check or name == "hub" else None
        self.child = subprocess.Popen(
            command,
            env=env,
            # Only the operator's coordinator reads the launch terminal.
            stdin=None if name == "hub" and not check else subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True,
            start_new_session=True,
        )

        def close(error, *_):
            # A failed check can leave the other caller waiting for a test
            # signal. Keep the original failure instead of timing out on exit.
            self.stop(crash=check and error is not None)

        cleanup.push(close)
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


def job_directory(root, identity):
    return Path(root) / "jobs" / hashlib.sha256(identity.encode()).hexdigest()


def exercise_native(start, ids):
    def send(process, operation):
        process.child.stdin.write(operation + "\n")
        process.child.stdin.flush()

    caller = start("hub", ["./jobs", ids["B"], "local"])
    caller.expect("waiting for processor")
    node = start("B", [os.environ["HEW_LIVE_FILTER"], ids["hub"], ids["A"]])
    node.expect("processor started")
    caller.expect("deployment refused")
    caller.expect("awaiting installation")
    send(node, "install")
    node.expect("installed ")
    send(caller, "installed")
    caller.expect("awaiting retirement")
    if any(Path("local-cache").rglob("*.wasm")):
        raise RuntimeError("native calls populated the portable cache")
    send(node, "retire")
    node.expect("retired")
    send(caller, "retired")
    caller.expect("portable fallback verified")
    # The same worker already holds this exact digest on disk and in
    # memory for the hub. Another grant must start with a cold lookup.
    other = start("A", ["./jobs", ids["B"], "other"])
    other.expect("independent upload verified")
    if other.child.wait(timeout=30):
        raise RuntimeError("second caller failed during shutdown")
    send(caller, "finished")
    if caller.child.wait(timeout=30):
        raise RuntimeError("native comparison failed during shutdown")
    node.stop()
    reference = Path("local.wasm").read_bytes()
    name = hashlib.sha256(reference).hexdigest() + ".wasm"
    for peer in ("hub", "A"):
        cache = job_directory("local-cache", ids[peer])
        if (
            list(cache.glob("*.wasm")) != [cache / name]
            or (cache / name).read_bytes() != reference
        ):
            raise RuntimeError(f"incorrect portable fallback for {peer}")
    if node.child.returncode or any(Path("local-cache").glob("*.wasm")):
        raise RuntimeError("portable fallback leaked into the deployment cache")


def exercise_jobs(start, worker, ids):
    # Both a truncated component and an oversized file at the right
    # digest must be replaceable without executing either damaged entry.
    root = Path("A-cache")
    jobs = job_directory(root, ids["hub"])
    jobs.mkdir(parents=True)
    digest = hashlib.sha256(Path("labels.wasm").read_bytes()).hexdigest()
    (jobs / f"{digest}.wasm").write_bytes(b"incomplete")
    numbered = hashlib.sha256(Path("numbered.wasm").read_bytes()).hexdigest()
    with (jobs / f"{numbered}.wasm").open("wb") as damaged:
        damaged.truncate(64 * 1024 * 1024)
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


def exercise_inbox(start, worker, ids):
    # Admit before any processor exists. A job selects an operator-provided
    # component by name. The worker receives no administration credential.
    Path("invalid.wasm").write_bytes(b"not a component")
    modules = job_modules(
        argparse.ArgumentParser(),
        ["normalize=labels.wasm", "number=numbered.wasm"],
    )
    caller = start(
        "hub", ["./coordinator", *job_arguments(modules), ids["A"], ids["B"]]
    )
    port = int(caller.expect("listening ").split()[1])

    def submit(seq, operation, label, target, status=202):
        body = json.dumps(
            {"seq": seq, "label": label, "target": ids[target] if target else ""}
        ).encode()
        request(port, "POST", f"/jobs/{operation}", status, body)

    def result(seq, name, digest, outcome, body=""):
        line = caller.expect(f"{outcome} ")
        if line != f"{outcome} {seq} {ids[name]}":
            raise RuntimeError(f"expected {outcome} for {seq} on {name}, got {line}")
        expected = dict(
            seq=seq,
            worker=ids[name],
            digest=digest,
            outcome=outcome,
            body=body,
            contract=None,
        )
        actual = json.loads(request(port, "GET", f"/results/{seq}", 200))
        if actual != expected:
            raise RuntimeError(f"expected {expected}, received {actual}")

    def publish(expected, path, reply, name="number"):
        message = dict(name=name, expected=expected, path=path)
        caller.child.stdin.write(json.dumps(message) + "\n")
        caller.child.stdin.flush()
        actual = caller.expect("publish")
        if actual != reply:
            raise RuntimeError(f"expected {reply}, received {actual}")

    numbered = hashlib.sha256(Path("numbered.wasm").read_bytes()).hexdigest()
    plain = hashlib.sha256(Path("labels.wasm").read_bytes()).hexdigest()
    submit(1, "../labels.wasm", "hidden", "B", 404)
    submit(1, "number", "  CAFÉ  ", "B")
    request(port, "GET", "/results/1", 202)
    submit(1, "number", "duplicate", "B", 409)
    # Both generations are admitted through one HTTP path, before either
    # worker connects. A rollback cannot rewrite either queued job.
    publish(numbered, "absent.wasm", "publish failed: cannot read component")
    publish(numbered, "labels.wasm", f"published number {plain}")
    publish(numbered, "numbered.wasm", "publish failed: stale digest")
    submit(2, "number", " West ", "A")
    publish(plain, "numbered.wasm", f"published number {numbered}")
    a = worker("A", jobs=True)
    result(2, "A", plain, "output", "west")
    b = worker("B", jobs=True)
    result(1, "B", numbered, "output", "1:café")
    submit(3, "number", "east", "B")
    result(3, "B", numbered, "output", "1:east")
    submit(4, "invalid", "skip", "B", 404)
    invalid = hashlib.sha256(Path("invalid.wasm").read_bytes()).hexdigest()
    publish("", "invalid.wasm", f"published invalid {invalid}", name="invalid")
    submit(4, "invalid", "skip", "B")
    result(4, "B", invalid, "rejected")
    submit(5, "normalize", "  ", "B")
    result(5, "B", plain, "filtered")
    # Four recent completions are retained in completion order.
    request(port, "GET", "/results/2", 404)
    request(port, "GET", "/results/1", 200)
    completion_count = 5
    if hasattr(signal, "SIGSTOP"):
        a.stop()
        caller.expect(f"left {ids['A']}")
        # Wait for the failure detector's observation, then queue a job
        # while the worker is paused. No replacement grant should be needed.
        b.child.send_signal(signal.SIGSTOP)
        try:
            caller.expect(f"paused {ids['B']}")
            submit(6, "normalize", " NORTH ", "B")
            request(port, "GET", "/results/6", 202)
            # The pinned job stays first. B can reuse the transform for 8,
            # then must serve 7 before it reuses that transform for 9.
            submit(7, "number", "South", "")
            submit(8, "normalize", "East", "")
            submit(9, "normalize", "West", "")
        finally:
            b.child.send_signal(signal.SIGCONT)
        caller.expect(f"resumed {ids['B']} ")
    else:
        submit(6, "normalize", " NORTH ", "B")
    result(6, "B", plain, "output", "north")
    if hasattr(signal, "SIGSTOP"):
        result(8, "B", plain, "output", "east")
        result(7, "B", numbered, "output", "1:south")
        result(9, "B", plain, "output", "west")
        completion_count += 3
    request(port, "GET", "/results/1", 404)
    caller.stop()
    report = json.loads(caller.expect("{"))
    if report != dict(
        queued=0,
        running=0,
        completed=completion_count,
        uncertain=0,
        duplicates=1,
        late=0,
        cancelled=0,
        rejected=1,
    ):
        raise RuntimeError(f"unexpected isolated totals {report}")
    for node in (a, b):
        node.stop()
        if any(line.startswith("{") for line in iter(node.lines.get, None)):
            raise RuntimeError("job-only worker made a production delivery")


def exercise_recovery(start, worker, ids):
    state = Path("durable")
    state.mkdir(mode=0o700)
    first = hashlib.sha256(Path("numbered.wasm").read_bytes()).hexdigest()
    second = hashlib.sha256(Path("labels.wasm").read_bytes()).hexdigest()

    def describe(component):
        spec = json.loads(
            run(
                NODE,
                "describe",
                "--component",
                component,
                "--operation",
                "acme.labels.normalize",
                "--revision",
                "1",
            )
        )
        Path(component + ".json").write_text(json.dumps(spec))
        return spec

    # A valid empty component can compile but cannot provide the router.
    Path("empty.wasm").write_bytes(b"\0asm\x0d\0\x01\0")
    for component, name, revision in [
        ("empty.wasm", "acme.labels.normalize", "1"),
        ("labels.wasm", "normalize", "1"),
        ("labels.wasm", "acme..normalize", "1"),
        ("labels.wasm", "acme.2labels.normalize", "1"),
        ("labels.wasm", "acme.labels.normalize", "0"),
        ("labels.wasm", "acme.labels.normalize", "-1"),
    ]:
        refusal = subprocess.run(
            [
                NODE,
                "describe",
                "--component",
                component,
                "--operation",
                name,
                f"--revision={revision}",
            ],
            capture_output=True,
            timeout=60,
        )
        if refusal.returncode <= 0 or refusal.stdout or not refusal.stderr:
            raise RuntimeError(
                f"unexpected descriptor for {component} {name} {revision}"
            )

    numbered = describe("numbered.wasm")
    plain = describe("labels.wasm")
    contract = dict(
        operation="acme.labels.normalize", revision=1, profile=plain["profile"]
    )
    if numbered["digest"] != first or plain["digest"] != second:
        raise RuntimeError("wrong component digest")

    def check_binding(port, digest):
        current = json.loads(request(port, "GET", "/contracts/normalize", 200))
        if current != dict(name="normalize", digest=digest, contract=contract):
            raise RuntimeError(f"unexpected operation: {current}")

    def open_queue(fresh=False):
        modules = {"normalize": "numbered.wasm.json"} if fresh else {}
        args = ["--state" if fresh else "--resume", str(state), *job_arguments(modules)]
        caller = start("hub", ["./coordinator", *args, ids["A"], ids["B"]])
        return caller, int(caller.expect("listening ").split()[1])

    def post(seq, name, label, status=202):
        body = json.dumps(dict(seq=seq, label=label, target=ids[name])).encode()
        request(port, "POST", "/jobs/normalize", status, body)

    def receipt(seq, name, digest, outcome, body=""):
        result = json.loads(request(port, "GET", f"/results/{seq}", 200))
        if result != dict(
            seq=seq,
            worker=ids[name],
            digest=digest,
            outcome=outcome,
            body=body,
            contract=contract,
        ):
            raise RuntimeError(f"wrong recovery receipt: {result}")

    def refused(reason):
        args = [
            "./coordinator",
            "--resume",
            str(state),
            "--jobs",
            "--",
            ids["A"],
            ids["B"],
        ]
        failed = start("hub", args)
        if failed.child.wait(timeout=15) == 0:
            raise RuntimeError("invalid recovery succeeded")
        failed.reader.join()
        lines = list(iter(failed.lines.get, None))
        if any(line.startswith("listening ") for line in lines) or not any(
            reason in line for line in lines
        ):
            raise RuntimeError(f"expected refusal for {reason}, got {lines}")

    caller, port = open_queue(True)
    refused("queue already open")
    post(1, "B", " CAFÉ ")

    def publish(path, expected_reply):
        update = dict(name="normalize", expected=first, path=path)
        caller.child.stdin.write(json.dumps(update) + "\n")
        caller.child.stdin.flush()
        actual = caller.expect("publish")
        if actual != expected_reply:
            raise RuntimeError(f"expected {expected_reply}, received {actual}")

    check_binding(port, first)
    request(port, "GET", "/contracts/missing", 404)
    refused_change = "publish failed: different transform contract"
    publish("labels.wasm", refused_change)
    for edit, reply in [
        (dict(revision=2), refused_change),
        (dict(operation="other.labels.normalize"), refused_change),
        (dict(profile=dict(plain["profile"], fuel=1)), refused_change),
        (dict(digest=first), "publish failed: component does not match descriptor"),
        (dict(size=0), "publish failed: component does not match descriptor"),
    ]:
        Path("labels.wasm.json").write_text(json.dumps(plain | edit))
        publish("labels.wasm.json", reply)
        check_binding(port, first)
    Path("labels.wasm.json").write_text(json.dumps(plain))
    publish("labels.wasm.json", f"published normalize {second}")
    post(2, "A", " WEST ")
    caller.stop(crash=True)
    # The old module is only referenced by a pending job. Replacing it
    # with another valid module must fail before the listener opens.
    old = state / "components" / first
    original = old.read_bytes()
    old.write_bytes(Path("labels.wasm").read_bytes())
    refused("transform digest mismatch")
    old.write_bytes(original)
    metadata = state / "queue.json"
    saved = metadata.read_bytes()
    damaged = json.loads(saved)
    damaged["payload"] += " "
    metadata.write_text(json.dumps(damaged))
    refused("queue checksum mismatch")
    metadata.write_bytes(saved)
    caller, port = open_queue()
    check_binding(port, second)
    post(2, "A", "duplicate", 409)
    request(port, "GET", "/results/1", 202)
    a = worker("A", jobs=True)
    caller.expect("output 2 ")
    receipt(2, "A", second, "output", "west")
    # Pause the only eligible worker before submitting its next job. The
    # coordinator must persist the claim before it can send the request.
    if hasattr(signal, "SIGSTOP"):
        a.child.send_signal(signal.SIGSTOP)
        try:
            post(3, "A", "held")
            caller.expect("claimed 3 ")
            caller.stop(crash=True)
        finally:
            a.child.send_signal(signal.SIGCONT)
        a.stop(crash=True)
        caller, port = open_queue()
        receipt(3, "A", second, "unknown")
        post(3, "A", "duplicate", 409)
    else:
        a.stop()
    caller.stop()
    caller, port = open_queue()
    receipt(2, "A", second, "output", "west")
    status = json.loads(request(port, "GET", "/status", 200))
    if status["uncertain"] != int(hasattr(signal, "SIGSTOP")) or status["queued"] != 1:
        raise RuntimeError(f"wrong restored counts: {status}")
    if hasattr(signal, "SIGSTOP"):
        receipt(3, "A", second, "unknown")
    b = worker("B", jobs=True)
    caller.expect("output 1 ")
    receipt(1, "B", first, "output", "1:café")
    if (state / "components" / first).exists():
        raise RuntimeError("retired transform still on disk")
    seq = 4 if hasattr(signal, "SIGSTOP") else 3
    post(seq, "B", " SOUTH ")
    caller.expect(f"output {seq} ")
    receipt(seq, "B", second, "output", "south")
    caller.stop()
    b.stop()
    print("recovered queued jobs, publication and receipts", flush=True)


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
    post(12, "waiting", "B")
    # B is gone. Its backlog must leave room for a free processor.
    post(13, "busy", "B", 429)
    post(13, "east")
    delivery(a, 13, "east")
    hub.expect(f"delivered 13 {ids['A']}")
    expected = dict(
        queued=2,
        running=0,
        completed=10,
        uncertain=1,
        duplicates=2,
        late=0,
        cancelled=0,
        rejected=0,
    )
    if json.loads(request(port, "GET", "/status", 200)) != expected:
        raise RuntimeError("unexpected job accounting before shutdown")
    hub.stop()
    hub.expect("cancelled 11")
    hub.expect("cancelled 12")
    if json.loads(hub.expect("{")) != dict(expected, queued=0, cancelled=2):
        raise RuntimeError("unsettled jobs at shutdown")


def job_modules(parser, specs):
    if not specs:
        return {"normalize": "labels.wasm", "number": "numbered.wasm"}
    modules = {}
    for spec in specs:
        name, _, filename = spec.partition("=")
        if name == "--" or not re.fullmatch(r"[A-Za-z0-9_-]+", name) or name in modules:
            parser.error(f"expected a unique job name, got {name!r}")
        path = Path(filename).resolve()
        if not path.is_file() or not 0 < path.stat().st_size <= 32 * 1024 * 1024:
            parser.error(
                f"expected NAME=FILE with a component of at most 32 MiB, got {spec!r}"
            )
        modules[name] = str(path)
    return modules


def job_arguments(modules):
    return ["--jobs", *(part for pair in modules.items() for part in pair), "--"]


def cluster(cleanup, tools, *, check=False, directory=Path("."), resume=False):
    """Enrol two peers and return launchers for a caller and its workers."""
    if not resume:
        run(HEW, "node", "authority", "--key", directory / "authority.key")
    ids = {name: enrol(name, directory, resume) for name in ("hub", "A", "B")}
    with socket.socket(socket.AF_INET, socket.SOCK_DGRAM) as sock:
        sock.bind(("127.0.0.1", 0))
        address = f"quic://127.0.0.1:{sock.getsockname()[1]}"

    def start(name, command):
        hub = name == "hub"
        env = dict(
            os.environ,
            **tools,
            HEW_LISTEN=address if hub else "[]",
            HEW_NODE_KEY=str(directory / f"{name}.key"),
            HEW_NODE_CLUSTER=str(directory / f"{name}.enrollment"),
            HEW_FIRST_LABEL="  WEST  ",
            HEW_NODE_SEEDS=json.dumps([] if hub else [address]),
        )
        env.setdefault("HEW_WORKERS", "3")
        return Process(cleanup, name, command, env, check)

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

    return start, worker, ids


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument(
        "--build-coordinator",
        type=Path,
        nargs=2,
        metavar=("CONTRACTS", "OUTPUT"),
        help="build only the caller from control.hew and processor.hew",
    )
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
    mode.add_argument(
        "--jobs",
        nargs="*",
        metavar="NAME=FILE",
        help="choose a fresh portable transform per request and read its result",
    )
    parser.add_argument(
        "--state",
        type=Path,
        help="create a private directory for a durable --jobs queue",
    )
    mode.add_argument(
        "--resume", type=Path, help="reopen a saved queue and its node identities"
    )
    args = parser.parse_args()
    if args.state and args.jobs is None:
        parser.error("--state requires --jobs")
    directory_arg = args.state or args.resume
    state = directory_arg.resolve() if directory_arg else None
    if args.resume and not (state / "queue.json").is_file():
        parser.error("cannot resume without queue.json")
    if args.build_coordinator:
        build_coordinator(*args.build_coordinator)
        return
    # The node also launches the compiler when it builds a guest.
    os.environ["HEW_LIVE_COMPILER"] = HEW
    if "HEW_LIVE_FILTER" in os.environ:
        os.environ["HEW_LIVE_FILTER"] = executable(os.environ["HEW_LIVE_FILTER"])
    for setting in ("HEW_LIVE_RUNTIME", "HEW_LIVE_WASM_LIB_DIR"):
        if os.environ.get(setting):
            os.environ[setting] = os.path.abspath(os.environ[setting])
    modules = job_modules(parser, args.jobs) if args.jobs is not None else {}
    with (
        tempfile.TemporaryDirectory(prefix="hew-processor-") as directory,
        ExitStack() as cleanup,
    ):
        root = Path(directory).resolve()
        cleanup.callback(os.chdir, Path.cwd())
        os.chdir(root)
        tools = build(root, args.check, args.actor, args.jobs, resume=bool(args.resume))
        if args.state:
            state.mkdir(mode=0o700)
        start, worker, ids = cluster(
            cleanup,
            tools,
            check=args.check,
            directory=state or Path("."),
            resume=bool(args.resume),
        )
        if args.check:
            exercise_jobs(start, worker, ids)
            exercise_native(start, ids)
            exercise_inbox(start, worker, ids)
            exercise_recovery(start, worker, ids)
        programs = job_arguments(modules) if modules else ["labels.wasm"]
        if args.resume:
            programs = ["--resume", str(state), *job_arguments({})]
        elif args.state:
            programs = ["--state", str(state), *programs]
        hub = start("hub", [root / "coordinator", *programs, ids["A"], ids["B"]])
        port = int(hub.expect("listening ").split()[1])
        if args.check:
            exercise(hub, worker, port, ids)
        else:
            hub.lines = None
            worker("A", jobs=bool(modules or args.resume))
            worker("B", jobs=bool(modules or args.resume))
            if args.resume:
                print(f"GET http://127.0.0.1:{port}/status", flush=True)
                print(
                    "Continue after the recovered sequence. Ctrl+C to drain.",
                    flush=True,
                )
            elif modules:
                for name in modules:
                    print(f"POST http://127.0.0.1:{port}/jobs/{name}", flush=True)
                print(f"GET http://127.0.0.1:{port}/results/1", flush=True)
                print("Start with sequence 1. Ctrl+C to drain.", flush=True)
            else:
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
