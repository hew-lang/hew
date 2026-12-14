"""Stable source paths for native archives and browser modules."""

from __future__ import annotations

import json
import os
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
# Where the remapped prefixes appear in DWARF and panic locations.
REMAPS = (("CARGO_HOME", ".cargo", "/cargo"), ("RUSTUP_HOME", ".rustup", "/rustup"))


def toolchain_home(variable: str, default: str) -> Path:
    value = os.environ.get(variable)
    return Path(value) if value else Path.home() / default


def remap_paths() -> list[str]:
    flags: list[str] = []
    roots = [(toolchain_home(v, d), display) for v, d, display in REMAPS]
    roots.append((REPO_ROOT, "/hew"))
    for root, display in roots:
        spellings = {str(root)}
        if root.exists():
            spellings.add(str(root.resolve()))
        flags.extend(
            f"--remap-path-prefix={path}={display}" for path in sorted(spellings)
        )
    return flags


def cargo_options(env: dict[str, str], flags: list[str]) -> list[str]:
    """Extend explicit flags in env, otherwise return additive Cargo options."""
    encoded = env.get("CARGO_ENCODED_RUSTFLAGS")
    plain = env.get("RUSTFLAGS")
    if encoded is not None or plain is not None:
        # The caller's flags already outrank every config source; extend them.
        caller = encoded.split("\x1f") if encoded is not None else plain.split()
        env["CARGO_ENCODED_RUSTFLAGS"] = "\x1f".join([f for f in caller if f] + flags)
        env.pop("RUSTFLAGS", None)
        return []
    # A `target.<cfg>` entry is joined with the `target.<triple>`
    # rustflags a wrapper such as cargo-xwin or cargo-zigbuild injects,
    # where an environment value would replace them.
    value = "[" + ", ".join(json.dumps(flag) for flag in flags) + "]"
    return ["--config", f"target.'cfg(all())'.rustflags={value}"]
