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

HERE = Path(__file__).resolve().parent
BINARY = "demo.exe" if os.name == "nt" else "demo"


def build(hew, root):
    home = root / "consumer"

    def command(directory, *args, hew_home=home, refusal=None):
        result = subprocess.run(
            [hew, *args],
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
        command(public, "key", "generate", hew_home=publisher)
        command(public, "publish", "--local", hew_home=publisher)

    authority = root / "authority.key"
    command(root, "node", "authority", "--key", authority)
    for role, engine in [
        ("coordinator", None),
        ("A", "engine.hew"),
        ("B", "alternative.hew"),
        ("upgraded", "upgraded.hew"),
        ("incompatible", "alternative.hew"),
        ("fallible", "fallible.hew"),
        ("next", None),
    ]:
        package = root / role
        package.mkdir()
        name = f"demo_{role.lower()}"
        print(f"Building {name}", flush=True)
        (package / "hew.toml").write_text(
            f'[package]\nname = "{name}"\nversion = "1.0.0"\n', encoding="utf-8"
        )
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
            command(package, "install", "--offline")
        entry = "worker.hew" if engine else f"{role}.hew"
        shutil.copyfile(HERE / entry, package / "main.hew")
        if engine:
            shutil.copyfile(HERE / engine, package / "engine.hew")
        # Build from the local installation without consulting the registry.
        command(package, "build", ".", "-o", BINARY, hew_home=package / "empty_home")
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
        self.process = subprocess.Popen(
            [package / BINARY],
            cwd=package,
            env=dict(os.environ, ROLE=role, COORDINATOR=address),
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

    def expect(self, event):
        try:
            line = self.lines.get(timeout=30)
        except Empty as error:
            raise RuntimeError(f"{self.role} timed out waiting for {event}") from error
        if line != event:
            raise RuntimeError(f"{self.role} expected {event!r}, got {line!r}")

    def send(self, line):
        self.process.stdin.write(line + "\n")
        self.process.stdin.flush()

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
        return f"127.0.0.1:{listener.getsockname()[1]}"


def run(root):
    address = local_address()

    with ExitStack() as cleanup:

        def start(role, endpoint=address):
            node = Node(root, role, endpoint)
            cleanup.callback(node.kill)
            return node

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
        second.send(endpoint)
        successor.expect("REFUSED B missing capacity")
        upgraded.send(endpoint)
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
    args = parser.parse_args()
    executable = shutil.which(args.hew)
    if not executable:
        parser.error(f"cannot find Hew compiler {args.hew!r}")
    with tempfile.TemporaryDirectory(prefix="hew-closed-worker-") as directory:
        workspace = Path(directory).resolve()
        build(Path(executable).resolve(), workspace)
        run(workspace)
