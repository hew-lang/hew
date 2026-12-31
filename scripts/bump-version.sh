#!/usr/bin/env bash
# Set the workspace base version for a release or the next development cycle.
# Usage: scripts/bump-version.sh 0.6.0-rc7
set -euo pipefail

new="${1:?usage: scripts/bump-version.sh <version, e.g. 0.6.0-rc7>}"
cd "$(dirname "$0")/.."

old=$(
    python3 - Cargo.toml <<'PY'
from pathlib import Path
import re
import sys

lines = Path(sys.argv[1]).read_text(encoding="utf-8").splitlines()
in_section = False
for line in lines:
    if line.strip() == "[workspace.package]":
        in_section = True
        continue
    if in_section and line.startswith("["):
        break
    if in_section:
        match = re.match(r'^version = "([^"]*)"$', line)
        if match:
            print(match.group(1))
            raise SystemExit(0)
raise SystemExit(1)
PY
) || {
    echo "workspace version not found in Cargo.toml" >&2
    exit 1
}
if [[ "$old" == "$new" ]]; then
    echo "already at $new; refreshing generated metadata"
else
    python3 - "$old" "$new" Cargo.toml \
        hew-sandbox-vm/package.json \
        hew-sandbox-vm/bytecode/package-v1.md \
        hew-sandbox-vm/test/*.mjs \
        hew-browser-compiler/package.json \
        hew-wasm-host/package.json \
        --optional \
        hew-sandbox-vm/package-lock.json \
        hew-browser-compiler/package-lock.json \
        hew-wasm-host/package-lock.json <<'PY'
from pathlib import Path
import sys

old, new, cargo_toml, *rest = sys.argv[1:]
if "--optional" in rest:
    split = rest.index("--optional")
    required_files = rest[:split]
    optional_files = rest[split + 1 :]
else:
    required_files = rest
    optional_files = []

# Validate and stage all edits in memory before writing any file so a missing
# required manifest cannot leave the checkout half-bumped.
cargo_path = Path(cargo_toml)
if not cargo_path.is_file():
    raise SystemExit(f"missing required version file: {cargo_toml}")
missing = [raw for raw in required_files if not Path(raw).is_file()]
if missing:
    raise SystemExit(f"missing required version file(s): {', '.join(missing)}")

lines = cargo_path.read_text(encoding="utf-8").splitlines(keepends=True)
in_section = False
updated_lines = []
for line in lines:
    stripped = line.strip()
    if stripped == "[workspace.package]":
        in_section = True
    elif in_section and stripped.startswith("["):
        in_section = False
    elif in_section and line.rstrip("\r\n") == f'version = "{old}"':
        newline = line[len(line.rstrip("\r\n")) :]
        line = f'version = "{new}"{newline}'
    updated_lines.append(line)

planned = [(cargo_path, "".join(updated_lines))]
for raw_path in required_files:
    path = Path(raw_path)
    planned.append((path, path.read_text(encoding="utf-8").replace(old, new)))
for raw_path in optional_files:
    path = Path(raw_path)
    if path.is_file():
        planned.append((path, path.read_text(encoding="utf-8").replace(old, new)))

for path, content in planned:
    path.write_text(content, encoding="utf-8")
PY
fi

# Update only workspace packages in every tracked lock that contains them.
python3 scripts/version-locks.py --update
"${MAKE:-make}" baselines # syntax data, fixtures and manifests that embed the version

echo "bumped $old -> $new; development builds derive -dev metadata from Git"
echo "before tagging a release, run make changes, then add docs/releases/v$new.md, its changelog entry and its BREAKING.md section"
