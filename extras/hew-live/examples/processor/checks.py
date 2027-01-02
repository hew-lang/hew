"""Process interruption and deployment checks for the source build."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import signal
import subprocess

from run import NODE, job_arguments, job_modules, request, run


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
        body = json.dumps(
            dict(seq=seq, label=label, target=ids[name] if name else "")
        ).encode()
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
    # Reopen with no live offers. Movable work for the absent profile
    # shares a backlog until a matching worker joins and takes the jobs.
    caller, port = open_queue()
    post(seq + 1, "", " FIRST ")
    post(seq + 2, "", " SECOND ")
    post(seq + 3, "", " RETRY ", 429)
    b = worker("B", jobs=True)
    for offset, body in [(1, "first"), (2, "second"), (3, "retry")]:
        if offset == 3:
            post(seq + offset, "", " RETRY ")
        caller.expect(f"output {seq + offset} ")
        receipt(seq + offset, "B", second, "output", body)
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
