"""The run cases of the core-acceptance suite as programs for run-parity.py."""

import os
import re
import shutil
import subprocess
import tomllib
from dataclasses import dataclass, field
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SUITE = ROOT / "tests/core-acceptance"
_IMPORT_RE = re.compile(r'^\s*(?:pub\s+)?import\s+"?([\w./-]+)', re.MULTILINE)


@dataclass
class Case:
    id: str
    source: Path
    stdout: str | None
    exit: int | None
    reports: str | None = None
    tests: dict[str, int] = field(default_factory=dict)
    stdin: str = ""
    argv: list = field(default_factory=list)
    env: dict = field(default_factory=dict)
    schedule: str | None = "schedule=fifo"
    fixtures: dict = field(default_factory=dict)
    timeout: float = 30
    engines: list = field(default_factory=list)
    workers: list = field(default_factory=list)
    platforms: list = field(default_factory=list)


def load(pattern: str = "") -> list[Case]:
    wanted = re.compile(pattern)
    cases = []
    for manifest in sorted((SUITE / "cases").glob("*.toml")):
        for case in tomllib.loads(manifest.read_text())["case"]:
            if case.get("kind", "run") != "run" or not wanted.search(case["id"]):
                continue
            expected = case["expected"]
            stdout = expected.get("stdout")
            if stdout is None:
                stdout = (SUITE / expected["stdout_file"]).read_text()
            fixtures = {}
            if "fixtures" in case:
                fixtures = {
                    file.name: str(file)
                    for file in (SUITE / case["fixtures"]).iterdir()
                    if file.is_file()
                }
            cases.append(
                Case(
                    id=case["id"],
                    source=(SUITE / case["source"]).resolve(),
                    stdout=stdout,
                    exit=expected["exit"],
                    reports=expected.get("reports"),
                    argv=case.get("argv", []),
                    env=case.get("env", {}),
                    # Host-clock cases specifically exercise execution outside
                    # the virtual clock, even on the single-thread WASI driver.
                    # What only a module host supplies has no virtual clock.
                    schedule=None
                    if case["id"].endswith(("-host-clock", "-realtime"))
                    or "module" in case.get("engines", [])
                    else case.get("deterministic", "schedule=fifo"),
                    fixtures=fixtures,
                    timeout=case["timeout_seconds"],
                    engines=case.get("engines", []),
                    workers=case.get("workers", []),
                    platforms=case.get("platforms", []),
                )
            )
    return cases


def package_root(source: Path) -> Path:
    """The directory a program's own imports are found below."""
    for directory in source.parents:
        if directory == ROOT:
            break
        if (directory / "hew.toml").is_file():
            return directory
    parents = [source.parent]
    for target in _IMPORT_RE.findall(source.read_text()):
        if target.startswith("../"):
            parents.append((source.parent / target).resolve().parent)
    return Path(os.path.commonpath(parents))


def project(source: Path) -> tuple[str, dict]:
    """The entry and the files of a program: its source and what it imports."""
    root = package_root(source)
    files = {}

    def add(path: Path) -> None:
        name = path.relative_to(root).as_posix()
        if name in files:
            return
        text = files[name] = path.read_text()
        for literal in re.findall(
            r'\b(?:include_str|include_bytes|embed)!\("([^"]+)"\)', text
        ):
            resource = (path.parent / literal).resolve()
            if resource.is_relative_to(root) and resource.is_file():
                files[resource.relative_to(root).as_posix()] = resource.read_text()
        for target in _IMPORT_RE.findall(text):
            if target.endswith(".hew"):
                member = (path.parent / target).resolve()
                if member.is_relative_to(root) and member.is_file():
                    add(member)
                continue
            first = re.split(r"[./]", target)[0]
            for base in {path.parent, root}:
                if (base / f"{first}.hew").is_file():
                    add(base / f"{first}.hew")
                if first and (base / first).is_dir():
                    for member in sorted((base / first).rglob("*")):
                        if (
                            member.suffix in (".hew", ".toml")
                            and member.is_file()
                            and ".hew" not in member.parts
                        ):
                            add(member)

    add(source)
    if (root / "hew.toml").is_file():
        # A package can import its own modules through its declared name.
        for member in sorted(root.rglob("*")):
            if (
                member.suffix in (".hew", ".toml")
                and member.is_file()
                and ".hew" not in member.parts
            ):
                add(member)
    return source.relative_to(root).as_posix(), files


def reports(stderr: str) -> str:
    """Keep the same lines as hew_testutil::program_end_reports."""
    headings = (
        "hew: program cannot finish",
        "hew: shutdown deadline",
        "hew: stopping",
        "hew: main ",
        "hew: exiting without",
    )
    result = ""
    within = False
    for line in stderr.splitlines():
        if not line.startswith("hew:   ") or line.startswith(
            ("hew:   in actor", "hew:   supervised")
        ):
            within = line.startswith(headings)
        if within:
            result += (
                re.sub(
                    r"running on worker [0-9]+", "running on worker N", line, count=1
                )
                + "\n"
            )
    return result


def additional(work: Path, pattern: str, hew: Path) -> list[Case]:
    """Standalone programs and deterministic test bodies outside acceptance."""
    seen = {case.source for case in load()}
    staged = {}
    cases = []
    for directory in ("tests/hew", "tests/vertical-slice/accept", "examples"):
        for path in sorted((ROOT / directory).rglob("*.hew")):
            name = path.relative_to(ROOT).as_posix()
            if (
                ".hew" in path.parts
                or not path.is_file()
                or path in seen
                or not re.search(pattern, name)
            ):
                continue
            source = path.read_text()
            if re.search(r"^(?:pub |async )*fn main\b", source, re.M):
                if (
                    name.startswith("examples/distributed/closed_worker/")
                    and not staged
                ):
                    staged = worker_packages(work, hew)
                cases.append(standalone(name, staged.get(path, path), work))
            if directory != "tests/hew" or "#[test]" not in source:
                continue
            functions = re.findall(
                r"((?:^#\[\w+\]\s*)+)fn (\w+)\(([^)]*)\)", source, re.M
            )
            tests = {
                fn: int("#[should_panic]" in attrs)
                for attrs, fn, params in functions
                if "#[test]" in attrs and "#[real_time]" not in attrs and not params
            }
            if not tests:
                continue
            # Select one ordinary test per fresh guest. Keep the original line
            # numbers, imports and bodies, including tests that should panic.
            entry, files = project(path)
            files[entry] = (
                "import std.os as parity_os; "
                + source
                + (
                    "\nfn main() {\n    let test_name = parity_os.args()[1];\n"
                    + "".join(
                        f'    if test_name == "{fn}" {{ {fn}(); return; }}\n'
                        for fn in tests
                    )
                    + '    panic("unknown test");\n}\n'
                )
            )
            for file, text in files.items():
                dest = work / path.stem / file
                dest.parent.mkdir(parents=True, exist_ok=True)
                dest.write_text(text)
            fixtures = {name: str(path)} if "tests/hew/" in source else {}
            if 'glob("std/' in source:
                fixtures.update(
                    {f"std/{p.name}": str(p) for p in (ROOT / "std").glob("*.hew")}
                )
            cases.append(
                Case(
                    name,
                    work / path.stem / entry,
                    None,
                    None,
                    tests=tests,
                    fixtures=fixtures,
                )
            )
    return cases


def worker_packages(work: Path, hew: Path) -> dict[Path, Path]:
    """Stage the public views used by closed_worker/run.py without starting nodes."""
    root = ROOT / "examples/distributed/closed_worker"
    provider, client, successor = (
        work / name for name in ("provider", "client", "successor")
    )
    for directory in (provider, client, successor):
        directory.mkdir()
    for source, dest in [
        ("contract", "contract"),
        ("upgraded", "engine"),
        ("retire/provider", "main"),
        ("retire/updated", "updated"),
        ("retire/original", "original"),
    ]:
        shutil.copy(root / f"{source}.hew", provider / f"{dest}.hew")
    for source, actor, dest in [
        ("engine", "Engine", successor / "contract.hew"),
        ("original", "Original", client / "view.hew"),
        ("main", "Audit", client / "audit.hew"),
    ]:
        dest.write_bytes(
            subprocess.check_output(
                [hew, "wire", "emit", f"{source}.hew", "--actor", actor],
                cwd=provider,
                timeout=30,
            )
        )
    shutil.copy(root / "workers.hew", successor)
    shutil.copy(root / "retire/legacy.hew", client / "operations.hew")
    shutil.copy(root / "next.hew", successor / "main.hew")
    shutil.copy(root / "retire/client.hew", client / "main.hew")
    return {
        root / "next.hew": successor / "main.hew",
        root / "retire/client.hew": client / "main.hew",
        root / "retire/provider.hew": provider / "main.hew",
    }


SERVES_HTTP = re.compile(r"\bhttp\.listen\(")


def standalone(name: str, path: Path, work: Path) -> Case:
    """Supply the files and arguments that the example or fixture consumes."""
    # The benchmarks run at full size, and the slowest needs half a minute.
    # A server waits for requests until the time limit.
    serves = SERVES_HTTP.search(path.read_text())
    case = Case(name, path, None, None, timeout=10 if serves else 180)

    def data(file, content):
        target = work / "inputs" / file
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(content)
        case.fixtures[file] = str(target)

    if path.stem in ("file_reader", "network_file_reader", "grep", "hew_grep"):
        for file in ("examples/test_input.txt", "examples/actor_fib.hew"):
            case.fixtures[file] = str(ROOT / file)
        if "grep" in path.stem:
            case.argv = ["Hello", "examples/test_input.txt"]
    if path.stem in ("order_batch", "order_totals"):
        data("order.json", b'{"items":[{"units":2,"unit_cents":50}]}')
        case.argv = ["order.json"]
    if name.endswith("jsonschema/tools/schema.hew"):
        case.fixtures["schema.json"] = str(path.parent.parent / "schema.json")
        case.argv = ["schema.json", "."]
    if path.parent.name == "calibration":
        case.argv = {
            "concurrency": ["actor_roundtrip", "2", "2"],
            "primitives": ["vector_scan", "2", "4"],
            "vector-iteration": ["shared", "full", "4"],
            "wait_cost": ["2", "1", "1", "1", "2"],
        }[path.stem]
        if path.stem == "wait_cost":
            case.stdin = "go\n"
    if path.stem == "wasi_fs_error_classification":
        data("root/present", b"test")
    if path.stem == "wasi_directory_preopen":
        data("root/payload", b"x" * 65536)
        data("root/empty", b"")
        data("root/child/value", b"inside")
        data("root/child/nest/file", b"")
        data("outside/value", b"outside")
    if path.stem == "browser_directory_handles":
        data("payload", bytes(65536))
        data("empty", b"")
        data("child/value", b"inside")
        data("child/nest/file", b"")
    return case


# This recursion alternates between nest and the closure passed to map.
# Even native O0 and O2 exhaust the stack at different entries.
OVERFLOW_REPORTS = {
    "stack-overflow-callback": [
        f"hew: failure: StackOverflow (215) at stack-overflow-callback.hew:{position}\n"
        for position in ("3:1", "5:29")
    ]
}


def chromium(case: Case, stderr: str | None = None):
    entry, files = project(case.source)
    env = {"HEW_SEED": "42", **case.env}
    if case.schedule is not None:
        env["HEW_DETERMINISTIC"] = case.schedule
    return dict(
        entry=entry,
        project=files,
        id=case.id,
        args=[case.id, *case.argv],
        env=env,
        files={
            name: list(Path(file).read_bytes()) for name, file in case.fixtures.items()
        },
        stdout=case.stdout,
        stderr=stderr,
        overflowReports=OVERFLOW_REPORTS.get(case.id),
        exit=case.exit,
        timeLimitMs=case.timeout * 1000,
    )


if __name__ == "__main__":
    import argparse
    import json
    import sys

    parser = argparse.ArgumentParser(
        description="Emit WASI acceptance cases for Chromium"
    )
    parser.add_argument("--partition", default="0/1")
    args = parser.parse_args()
    shard, count = map(int, args.partition.split("/"))
    if not 0 <= shard < count:
        parser.error("expected a partition K/N with 0 <= K < N")
    selected = [c for c in load() if "wasi" in c.engines]
    json.dump([chromium(c) for c in selected[shard::count]], sys.stdout)
