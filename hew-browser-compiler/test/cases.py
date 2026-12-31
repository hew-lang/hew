"""Read the same run expectations and fixtures as xtask wasm-host-cases."""

import argparse
import json
from pathlib import Path
import sys
import tomllib

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("--partition", default="0/1", help="zero-based shard K/N")
args = parser.parse_args()
shard, count = map(int, args.partition.split("/"))
if not 0 <= shard < count:
    parser.error("expected a partition K/N with 0 <= K < N")

root = Path(__file__).resolve().parents[2] / "tests/core-acceptance"
cases = []
module_dirs = [d for d in (root / "cases").iterdir() if d.is_dir()]
for manifest in sorted((root / "cases").glob("*.toml")):
    for case in tomllib.loads(manifest.read_text())["case"]:
        if not {"wasi", "module"} & set(case.get("engines", [])):
            continue
        expected = case["expected"]
        stdout = expected.get("stdout")
        if stdout is None:
            stdout = (root / expected["stdout_file"]).read_text()
        files = {}
        if "fixtures" in case:
            for file in (root / case["fixtures"]).iterdir():
                if file.is_file():
                    files[file.name] = list(file.read_bytes())
        src = root / case["source"]
        source = src.read_text()
        project = {}
        if case["source"].startswith("fixtures/"):
            project = {
                str(f.relative_to(src.parent)): f.read_text()
                for f in src.parent.rglob("*.hew")
            }
        elif src.parent == root / "cases":
            # Imports under cases/ live in sibling module directories.
            for directory in module_dirs:
                if directory.name in source:
                    project[src.name] = source
                    for module in directory.rglob("*.hew"):
                        project[str(module.relative_to(src.parent))] = (
                            module.read_text()
                        )
        cases.append(
            dict(
                entry=src.name,
                project=project,
                id=case["id"],
                source=source,
                args=[case["id"] + "-O0.wasm", *case.get("argv", [])],
                env={
                    # What only a module host supplies has no virtual clock.
                    **(
                        {}
                        if "module" in case["engines"]
                        else {
                            "HEW_DETERMINISTIC": case.get(
                                "deterministic", "schedule=fifo"
                            )
                        }
                    ),
                    **case.get("env", {}),
                },
                files=files,
                stdout=stdout,
                exit=expected["exit"],
                timeLimitMs=case["timeout_seconds"] * 1000,
            )
        )
json.dump(cases[shard::count], sys.stdout)
