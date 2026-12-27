"""Build independent Hew packages and exercise them over authenticated TCP."""

import argparse
from contextlib import ExitStack
import json
import os
from pathlib import Path
from queue import Empty, Queue
import shutil
import socket
import subprocess
import tempfile
from threading import Thread
from time import monotonic_ns

HERE = Path(__file__).resolve().parent
BINARY = "demo.exe" if os.name == "nt" else "demo"


def build(hew, root, *, scenario=None, provider_hew=None):
    home = root / "consumer"

    def command(directory, *args, hew_home=home, refusal=None, compiler=hew):
        result = subprocess.run(
            [compiler, *args],
            cwd=directory,
            env=dict(
                os.environ, HEW_HOME=str(hew_home), HEW_REGISTRY="http://127.0.0.1:9"
            ),
            check=refusal is None,
            stderr=subprocess.PIPE if refusal else None,
            timeout=180,
            stdout=subprocess.PIPE,
            text=True,
            encoding="utf-8",
        )
        if refusal and (result.returncode != 1 or refusal not in result.stderr):
            raise RuntimeError(f"expected {refusal!r}, got {result.stderr!r}")
        return result.stdout

    authority = root / "authority.key"
    command(root, "node", "authority", "--key", authority)

    def create_package(role):
        package = root / role
        package.mkdir()
        name = f"demo_{role.lower()}"
        print(f"Building {name}", flush=True)
        (package / "hew.toml").write_text(
            f'[package]\nname = "{name}"\nversion = "1.0.0"\n', encoding="utf-8"
        )
        return package

    def compile_package(package, compiler=hew):
        command(
            package,
            "build",
            ".",
            "-o",
            BINARY,
            hew_home=package / "empty_home",
            compiler=compiler,
        )
        command(
            package,
            "node",
            "admit",
            "--authority",
            authority,
            "--key",
            "node.key",
            "--output",
            "node.enrollment",
        )

    if scenario == "recover":
        sources = HERE / "reservations"
        for version, role, caller in [
            ("original", "warehouse", "dispatch"),
            ("updated", "replacement", "next"),
        ]:
            worker = create_package(role)
            shutil.copyfile(HERE / "worker.hew", worker / "main.hew")
            shutil.copyfile(sources / "engine.hew", worker / "engine.hew")
            shutil.copyfile(sources / f"{version}.hew", worker / "view.hew")
            compile_package(worker, provider_hew or hew)
            client = create_package(caller)
            contract = command(
                worker,
                "wire",
                "emit",
                "engine.hew",
                "--actor",
                "Engine",
                compiler=provider_hew or hew,
            )
            (client / "view.hew").write_text(contract, encoding="utf-8")
            shutil.copyfile(HERE / "retire/client.hew", client / "main.hew")
            shutil.copyfile(sources / f"{caller}.hew", client / "operations.hew")
            shutil.copyfile(sources / "inbox.hew", client / "inbox.hew")
            (client / "inbox.json").write_text('{"orders":[]}', encoding="utf-8")
            if caller == "next":
                shutil.copyfile(sources / "reconnect.hew", client / "reconnect.hew")
                # A rolling client can request either published contract.
                shutil.copyfile(root / "dispatch/view.hew", client / "original.hew")
            compile_package(client)
        return

    if scenario == "retire":
        provider = create_package("provider")
        compiler = provider_hew or hew
        shutil.copyfile(HERE / "contract.hew", provider / "contract.hew")
        shutil.copyfile(HERE / "upgraded.hew", provider / "engine.hew")
        for source in ("updated.hew", "original.hew", "provider.hew"):
            target = "main.hew" if source == "provider.hew" else source
            shutil.copyfile(HERE / "retire" / source, provider / target)
        compile_package(provider, compiler)

        def emit(source, actor):
            return command(
                provider, "wire", "emit", source, "--actor", actor, compiler=compiler
            )

        for role, actor in [("legacy", "Original"), ("modern", "Updated")]:
            package = create_package(role)
            (package / "view.hew").write_text(
                emit(f"{actor.lower()}.hew", actor),
                encoding="utf-8",
            )
            if role == "legacy":
                (package / "audit.hew").write_text(
                    emit("main.hew", "Audit"), encoding="utf-8"
                )
            shutil.copyfile(HERE / "retire/client.hew", package / "main.hew")
            shutil.copyfile(HERE / "retire" / f"{role}.hew", package / "operations.hew")
            compile_package(package)
        original = root / "legacy/view.hew"
        updated = root / "modern/view.hew"
        command(root, "wire", "check", updated, "--against", original)
        command(
            root,
            "wire",
            "check",
            original,
            "--against",
            updated,
            refusal="missing service operation `Worker.capacity`",
        )
        return

    # Only the publisher has the reference actor and the generated package.
    with tempfile.TemporaryDirectory(dir=root) as directory:
        publisher = Path(directory)
        # Share the local registry with consumers, never the signing key.
        (publisher / "config.toml").write_text(
            '[defaults]\nauthor = "Hew project"\nlicense = "MIT OR Apache-2.0"\n'
            f"[registry]\npath = {json.dumps(str(home / 'packages'), ensure_ascii=False)}\n",
            encoding="utf-8",
        )
        shutil.copyfile(HERE / "reference.hew", publisher / "reference.hew")
        public = publisher / "contract"
        command(
            publisher,
            "wire",
            "emit",
            "reference.hew",
            "--actor",
            "Worker",
            "--package",
            public,
            hew_home=publisher,
        )
        contract = (public / "contract.hew").read_text(encoding="utf-8")
        if contract != (HERE / "contract.hew").read_text(encoding="utf-8"):
            raise RuntimeError(
                "contract.hew differs from hew wire emit reference.hew --actor Worker"
            )
        command(public, "pkg", "key", "generate", hew_home=publisher)
        command(public, "pkg", "publish", "--local", hew_home=publisher)

    for role, engine in [
        ("coordinator", None),
        ("A", "engine.hew"),
        ("B", "alternative.hew"),
        ("upgraded", "upgraded.hew"),
        ("incompatible", "alternative.hew"),
        ("fallible", "fallible.hew"),
        ("next", None),
    ]:
        package = create_package(role)
        if role == "next":
            # Give the new coordinator only the public Worker interface and data.
            view = command(
                root / "upgraded", "wire", "emit", "engine.hew", "--actor", "Engine"
            )
            (package / "contract.hew").write_text(view, encoding="utf-8")
        elif role == "incompatible":
            changed = contract.replace("value: i64 @1;", "value: i64 @9;")
            (package / "contract.hew").write_text(changed, encoding="utf-8")
        else:
            with (package / "hew.toml").open("a", encoding="utf-8") as manifest:
                manifest.write('[dependencies]\ncontract = "0.1.0"\n')
            command(package, "pkg", "install", "--offline")
        entry = "worker.hew" if engine else f"{role}.hew"
        shutil.copyfile(HERE / entry, package / "main.hew")
        if not engine:
            shutil.copyfile(HERE / "workers.hew", package / "workers.hew")
        if engine:
            shutil.copyfile(HERE / engine, package / "engine.hew")
        compile_package(package)

    original = root / "coordinator/.hew/packages/contract/contract.hew"
    successor = root / "next/contract.hew"
    for provider, required, refusal in [
        ("B", original, None),
        ("upgraded", original, None),
        ("B", successor, "missing service operation `Worker.capacity`"),
        ("upgraded", successor, None),
        ("incompatible", original, "changed tag of `Operand.value` from @1 to @9"),
        ("fallible", original, "added `fails string`"),
    ]:
        command(
            root / provider,
            "wire",
            "check",
            "engine.hew",
            "--against",
            required,
            refusal=refusal,
        )
        client = "next" if required == successor else "coordinator"
        print(f"CHECK {provider} for {client}: {refusal or 'compatible'}", flush=True)


class Node:
    def __init__(self, root, role, address):
        self.role = role
        self.lines = Queue()
        package = root / role
        # These nodes share one host. Avoid creating a full host-sized
        # scheduler for each process in the cluster.
        env = dict(os.environ, ROLE=role, COORDINATOR=address)
        env.setdefault("HEW_WORKERS", "2")
        self.process = subprocess.Popen(
            [package / BINARY],
            cwd=package,
            env=env,
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            text=True,
            encoding="utf-8",
        )
        # Pipes also work on Windows, where select() accepts only sockets.
        Thread(target=self.read_output, daemon=True).start()

    def read_output(self):
        for line in self.process.stdout:
            print(line.rstrip(), flush=True)
            self.lines.put(line.rstrip())
        self.lines.put(None)

    def read(self, event):
        try:
            line = self.lines.get(timeout=30)
        except Empty as error:
            raise RuntimeError(f"{self.role} timed out waiting for {event}") from error
        if line is None:
            raise RuntimeError(f"{self.role} exited before {event}")
        return line

    def expect(self, event):
        line = self.read(event)
        if line != event:
            raise RuntimeError(f"{self.role} expected {event!r}, got {line!r}")

    def send(self, line):
        self.process.stdin.write(line + "\n")
        self.process.stdin.flush()

    def connect_to(self, address):
        self.send(address)
        self.expect("CONNECTED next")

    def finish(self):
        self.process.stdin.close()
        status = self.process.wait(timeout=15)
        if status:
            raise RuntimeError(f"{self.role} exited with status {status}")

    def kill(self):
        if self.process.poll() is None:
            self.process.kill()
        self.process.wait(timeout=15)


def local_address():
    with socket.socket() as listener:
        listener.bind(("127.0.0.1", 0))
        return f"tcp://127.0.0.1:{listener.getsockname()[1]}"


def retire(start):
    def identity(client):
        prefix = f"READY {client.role} "
        line = client.read(prefix)
        if not line.startswith(prefix) or not line[len(prefix) :]:
            raise RuntimeError(f"expected a client identity, got {line!r}")
        return line[len(prefix) :]

    legacy = start("legacy")
    first = identity(legacy)
    address = local_address()
    modern = start("modern", address)
    second = identity(modern)
    provider = start("provider")
    provider.expect(f"OFFER original to legacy {first}")
    provider.send(address)
    provider.expect(f"CONNECTED modern {second}")

    legacy.send("start")
    provider.expect("IN_FLIGHT original 9")
    provider.send("drain")
    provider.expect("DRAIN original outstanding=1")
    modern.send("draining")
    modern.expect("DONE updated 10 100")
    provider.send("release")
    legacy.expect("DONE original 9 81")
    legacy.expect("DECLINED original draining")

    provider.send("retire")
    provider.expect("RETIRED original outstanding=0")
    legacy.send("retired")
    legacy.expect("REFUSED original revoked")
    provider.send("reconnect")
    legacy.expect("REFUSED original after reconnect attempts=2")
    modern.send("retired")
    modern.expect("DONE updated 11 121")
    provider.send("finish")
    provider.expect("STOP provider original-attempts=2 worker-calls=4")
    provider.finish()
    legacy.finish()
    modern.finish()


def recover(root, start):
    def client(role, address=None):
        node = start(role) if address is None else start(role, address)
        if not node.read("client ready").startswith(f"READY {role} "):
            raise RuntimeError(f"{role} did not start")
        return node

    def try_upgrade(worker, expected):
        address = local_address()
        successor = client("next", address)
        successor.send(worker.role)
        worker.connect_to(address)
        successor.expect(expected)
        successor.finish()

    def check_inbox(role, expected):
        data = json.loads((root / role / "inbox.json").read_text(encoding="utf-8"))
        actual = [(entry["number"], entry["units"]) for entry in data["orders"]]
        if actual != expected:
            raise RuntimeError(f"expected {role} inbox {expected}, got {actual}")
        return len(actual)

    inventory = root / "inventory.json"
    inventory.write_text('{"available":10,"receipts":[]}', encoding="utf-8")
    dispatcher = client("dispatch")
    first = start("warehouse")
    try_upgrade(first, "REFUSED warehouse missing available")
    dispatcher.send("reserve")
    dispatcher.expect("QUEUED 27")
    # The first acknowledgement covers a write of the entire accepted prefix.
    check_inbox("dispatch", [(27, 2), (29, 1)])
    dispatcher.expect("QUEUED 29")
    dispatcher.expect("BUSY 30")
    first.expect("COMMITTED warehouse 27")
    first.kill()
    dispatcher.expect("UNKNOWN 27")

    dispatcher.kill()
    check_inbox("dispatch", [(27, 2), (29, 1)])

    # Give the restarted client only its own disk and a fresh connection.
    # No order numbers or quantities come from the launcher on recovery.
    hub = local_address()
    restarted = monotonic_ns()
    dispatcher = client("dispatch", hub)
    dispatcher.send("recover")
    dispatcher.expect("RECOVERING depth=2")
    replacement = start("replacement", hub)
    dispatcher.expect("RECOVERED 27 left=8")
    recovery_ns = monotonic_ns() - restarted
    check_inbox("dispatch", [(29, 1)])
    try_upgrade(replacement, "RESERVED 28 left=5")
    dispatcher.send("resume")
    dispatcher.expect("RECOVERED 29 left=4")
    check_inbox("dispatch", [])
    dispatcher.send("resume")
    dispatcher.expect("REPLAYED 27 left=8")
    replacement.finish()
    replacement.expect("STOP replacement calls=7")

    restored = start("warehouse", hub)
    dispatcher.send("rollback")
    dispatcher.expect("QUEUED 30")
    dispatcher.expect("RESTORED 30 left=3")

    # Change the caller first. The same process stays up for the worker
    # upgrade and rollback, with one inventory writer throughout.
    address = local_address()
    rolling = client("next", address)
    rolling.send("roll")
    restored.connect_to(address)
    rolling.expect("ORIGINAL 31 left=2")
    restored.finish()
    restored.expect("STOP warehouse calls=3")

    # Use acknowledgements as barriers. The new worker cannot accept
    # an order until the coordinator has demonstrated its queue bound.
    def offer(order):
        rolling.send(str(order))
        rolling.expect(f"QUEUED {order}")

    gap = monotonic_ns()
    offer(32)
    offer(31)
    # Write the entire burst before consuming any acknowledgement.
    burst = range(33, 49)
    rolling.send("\n".join(map(str, burst)))
    for order in burst:
        rolling.expect(f"BUSY {order}")
    depth = check_inbox("next", [(32, 1), (31, 1)])
    upgraded = start("replacement", hub)
    upgraded.connect_to(address)
    rolling.expect("UPDATED 32 left=1")
    upgrade_ns = monotonic_ns() - gap
    rolling.expect("REPLAYED 31 left=2")
    upgraded.finish()
    upgraded.expect("STOP replacement calls=4")

    gap = monotonic_ns()
    offer(33)
    offer(32)
    check_inbox("next", [(33, 1), (32, 1)])
    rollback = start("warehouse", hub)
    rollback.connect_to(address)
    rolling.expect("DEAD previous warehouse")
    rolling.expect("RESTORED 33 left=0")
    rollback_ns = monotonic_ns() - gap
    rolling.expect("REPLAYED 32 left=1")
    # A steady caller waits for a receipt before sending the next request.
    # Historic replies should survive even though no stock remains.
    steady = [(29, 4), (30, 3)] * 8
    started = monotonic_ns()
    replies = []
    for order, balance in steady:
        offer(order)
        rolling.expect(f"REPLAYED {order} left={balance}")
        replies.append(monotonic_ns() - started)
    rolling.send("end")
    rolling.finish()
    rollback.finish()
    rollback.expect(f"STOP warehouse calls={2 + len(steady)}")
    dispatcher.finish()
    check_inbox("next", [])
    check_inbox("dispatch", [])
    print(f"Full inbox: {depth} pending, {len(burst)} refused")
    print(
        f"Steady calls: first reply in {replies[0] / 1e6:.1f} ms, "
        f"{len(replies)} receipts in {replies[-1] / 1e6:.1f} ms"
    )
    print(f"Coordinator restart to first receipt: {recovery_ns / 1e6:.1f} ms")
    state = json.loads(inventory.read_text(encoding="utf-8"))
    expected = [
        (27, 2, 8),
        (28, 3, 5),
        (29, 1, 4),
        (30, 1, 3),
        (31, 1, 2),
        (32, 1, 1),
        (33, 1, 0),
    ]
    receipts = [(r["order"], r["units"], r["left"]) for r in state["receipts"]]
    if state["available"] != 0 or receipts != expected:
        raise RuntimeError(f"incorrect inventory after rollback: {state}")
    print(
        f"First reply after worker exit: upgrade {upgrade_ns / 1e6:.1f} ms, "
        f"rollback {rollback_ns / 1e6:.1f} ms"
    )


def run(root, scenario=None):
    address = local_address()

    with ExitStack() as cleanup:

        def start(role, endpoint=address):
            node = Node(root, role, endpoint)
            cleanup.callback(node.kill)
            return node

        if scenario == "recover":
            recover(root, start)
            return
        if scenario == "retire":
            retire(start)
            return

        hub = start("coordinator")
        hub.expect("READY coordinator")
        first = start("A")
        hub.expect("DONE A 1 16")
        second = start("B")
        hub.expect("DONE B 2 25")
        first.expect("IN_FLIGHT A 3")
        if first.process.poll() is not None:
            raise RuntimeError("worker A exited before removal")
        first.kill()
        hub.expect("RETRY 3")
        hub.expect("DONE B 3 36")
        hub.expect("DONE B 4 49")
        incompatible = start("incompatible")
        hub.expect("REFUSED incompatible")
        fallible = start("fallible")
        hub.expect("REFUSED fallible")
        upgraded = start("upgraded")
        hub.expect("DONE upgraded 5 64")
        hub.expect("DONE B 6 81")
        endpoint = local_address()
        successor = start("next", endpoint)
        successor.expect("READY next")
        second.connect_to(endpoint)
        successor.expect("REFUSED B missing capacity")
        upgraded.connect_to(endpoint)
        successor.send("upgraded")
        successor.expect("DONE capacity=1 7 100")
        successor.finish()
        hub.send("resume")
        hub.expect("DONE upgraded 8 121")
        hub.finish()
        for node, count in [
            (second, 8),
            (upgraded, 6),
            (incompatible, 0),
            (fallible, 0),
        ]:
            node.finish()
            node.expect(f"STOP {node.role} calls={count}")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--hew", default="hew", help="Hew compiler executable")
    scenario = parser.add_mutually_exclusive_group()
    scenario.add_argument(
        "--recover",
        action="store_const",
        dest="scenario",
        const="recover",
        help="restart the coordinator with a lost receipt and a queued order",
    )
    scenario.add_argument(
        "--retire",
        action="store_const",
        dest="scenario",
        const="retire",
        help="drain and retire the first service view",
    )
    parser.add_argument(
        "--provider-hew", type=Path, help="use a separate compiler for the provider"
    )
    args = parser.parse_args()
    if args.provider_hew and not args.scenario:
        parser.error("--provider-hew requires --retire or --recover")
    executable = shutil.which(args.hew)
    if not executable:
        parser.error(f"cannot find Hew compiler {args.hew!r}")
    with tempfile.TemporaryDirectory(prefix="hew-closed-worker-") as directory:
        workspace = Path(directory).resolve()
        provider = args.provider_hew.resolve() if args.provider_hew else None
        build(
            Path(executable).resolve(),
            workspace,
            scenario=args.scenario,
            provider_hew=provider,
        )
        run(workspace, args.scenario)
