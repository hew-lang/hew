#!/usr/bin/env python3
"""Refresh or verify tracked Cargo and npm locks containing workspace packages."""

import glob
import json
import subprocess
import sys
import tomllib
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SANDBOX_VM_PACKAGE = ROOT / "hew-sandbox-vm" / "package.json"
SANDBOX_VM_LOCK = ROOT / "hew-sandbox-vm" / "package-lock.json"
BROWSER_COMPILER_PACKAGE = ROOT / "hew-browser-compiler" / "package.json"
WASM_HOST_PACKAGE = ROOT / "hew-wasm-host" / "package.json"
BROWSER_COMPILER_LOCK = ROOT / "hew-browser-compiler" / "package-lock.json"
WASM_HOST_LOCK = ROOT / "hew-wasm-host" / "package-lock.json"


def load(path: Path) -> dict:
    with path.open("rb") as file:
        return tomllib.load(file)


def main() -> None:
    if sys.argv[1:] not in (["--update"], ["--check"]):
        raise SystemExit("usage: version-locks.py --update|--check")
    workspace = load(ROOT / "Cargo.toml")["workspace"]
    version = workspace["package"]["version"]
    names = set()
    for pattern in workspace["members"]:
        for member in glob.glob(str(ROOT / pattern)):
            manifest = Path(member) / "Cargo.toml"
            if manifest.is_file():
                names.add(load(manifest)["package"]["name"])
    locks = subprocess.check_output(
        ["git", "ls-files", "*Cargo.lock"], cwd=ROOT, text=True
    ).splitlines()
    failures = []
    for lock in locks:
        path = ROOT / lock
        packages = [
            package
            for package in load(path)["package"]
            if package["name"] in names and "source" not in package
        ]
        if not packages:
            continue
        if sys.argv[1] == "--update":
            subprocess.run(
                [
                    "cargo",
                    "update",
                    "--workspace",
                    "--manifest-path",
                    str(path.parent / "Cargo.toml"),
                ],
                cwd=ROOT,
                check=True,
            )
        else:
            failures.extend(
                f"{lock}: {package['name']} is {package['version']}, expected {version}"
                for package in packages
                if package["version"] != version
            )

    tracked_npm = set(
        subprocess.check_output(
            [
                "git",
                "ls-files",
                "hew-sandbox-vm/package.json",
                "hew-sandbox-vm/package-lock.json",
                "hew-browser-compiler/package.json",
                "hew-wasm-host/package.json",
                "hew-browser-compiler/package-lock.json",
                "hew-wasm-host/package-lock.json",
            ],
            cwd=ROOT,
            text=True,
        ).splitlines()
    )
    for rel, path, check_root_package in (
        ("hew-sandbox-vm/package.json", SANDBOX_VM_PACKAGE, False),
        ("hew-sandbox-vm/package-lock.json", SANDBOX_VM_LOCK, True),
        ("hew-browser-compiler/package.json", BROWSER_COMPILER_PACKAGE, False),
        ("hew-wasm-host/package.json", WASM_HOST_PACKAGE, False),
        ("hew-browser-compiler/package-lock.json", BROWSER_COMPILER_LOCK, True),
        ("hew-wasm-host/package-lock.json", WASM_HOST_LOCK, True),
    ):
        if rel not in tracked_npm:
            continue
        if not path.exists():
            if sys.argv[1] == "--update" and check_root_package:
                continue
            failures.append(f"{rel}: tracked file is missing")
            continue
        data = json.loads(path.read_text(encoding="utf-8"))
        if sys.argv[1] == "--update":
            changed = False
            if data.get("version") != version:
                data["version"] = version
                changed = True
            if check_root_package:
                root_pkg = data.get("packages", {}).get("")
                if isinstance(root_pkg, dict) and root_pkg.get("version") != version:
                    root_pkg["version"] = version
                    changed = True
            if changed:
                path.write_text(json.dumps(data, indent=2) + "\n", encoding="utf-8")
        else:
            if data.get("version") != version:
                failures.append(
                    f"{rel}: version is {data.get('version')!r}, expected {version!r}"
                )
            if check_root_package:
                root_pkg = data.get("packages", {}).get("")
                root_ver = (
                    root_pkg.get("version") if isinstance(root_pkg, dict) else None
                )
                if root_ver != version:
                    failures.append(
                        f'{rel}: packages[""].version is {root_ver!r}, expected {version!r}'
                    )

    if failures:
        raise SystemExit("\n".join(failures))


if __name__ == "__main__":
    main()
