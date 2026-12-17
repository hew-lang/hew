"""Start an isolated Hew queue and two authenticated processors on loopback."""

import argparse
from contextlib import ExitStack
import http.client
import json
import os
from pathlib import Path
import queue
import re
import shutil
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
    public = json.loads(run(HEW, "node", "identity", "--format", "json", "--key", key))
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


def stage_caller(contracts, project):
    """Give the operator and its tests the same public interfaces and sources."""
    for module in ("control.hew", "processor.hew"):
        shutil.copyfile(contracts / module, project / module)
    for module in ("main.hew", "pool.hew", "portable.hew"):
        shutil.copyfile(HERE / module, project / module)


def build_coordinator(contracts, output):
    """Build a caller from a provider's public interfaces in a fresh project."""
    with tempfile.TemporaryDirectory(prefix="hew-caller-") as scratch:
        project = Path(scratch)
        stage_caller(contracts, project)
        subprocess.run(
            [HEW, "build", "main.hew", "-o", output.resolve()],
            cwd=project,
            check=True,
            timeout=180,
        )


def emit_contracts(root, transport, check=False):
    contracts = root / "contracts"
    contracts.mkdir()
    for role in ("Control", "Processor"):
        contract = run(HEW, "wire", "emit", "--actor", role, transport / "node.hew")
        path = contracts / f"{role.lower()}.hew"
        path.write_text(contract + "\n")
        if check:
            run(HEW, "wire", "check", transport / "node.hew", "--against", path)
    return contracts


def build(root, check, actor, jobs, *, resume=False):
    compiler = Path(HEW).resolve()
    runtime = os.environ.get(
        "HEW_LIVE_RUNTIME", compiler.parent.parent / "lib/hew/libhew.so"
    )
    installed = compiler.parent.parent / "lib/hew/live-node"
    if not check and "HEW_LIVE_RUNTIME" not in os.environ and installed.is_dir():
        transport = installed
        contracts = HERE / "contracts"
        if not contracts.is_dir():
            contracts = emit_contracts(root, transport)
    else:
        transport = root / "transport"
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
        contracts = emit_contracts(root, transport, check)
    build_coordinator(contracts, root / "coordinator")
    if check:
        caller = root / "caller"
        caller.mkdir()
        stage_caller(contracts, caller)
        for module in ("queue_test.hew", "jobs.hew"):
            shutil.copyfile(HERE / module, caller / module)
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
    parser.set_defaults(check=False)
    if (HERE / "checks.py").is_file():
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
            import checks

            checks.exercise_jobs(start, worker, ids)
            checks.exercise_native(start, ids)
            checks.exercise_inbox(start, worker, ids)
            checks.exercise_recovery(start, worker, ids)
        programs = job_arguments(modules) if modules else ["labels.wasm"]
        if args.resume:
            programs = ["--resume", str(state), *job_arguments({})]
        elif args.state:
            programs = ["--state", str(state), *programs]
        hub = start("hub", [root / "coordinator", *programs, ids["A"], ids["B"]])
        port = int(hub.expect("listening ").split()[1])
        if args.check:
            checks.exercise(hub, worker, port, ids)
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
