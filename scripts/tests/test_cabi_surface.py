#!/usr/bin/env python3
"""Self-tests for the census-only C ABI manifest verifier."""

from __future__ import annotations

import importlib.util
import json
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Any, Callable
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[2]
GENERATOR = ROOT / "scripts" / "generate-cabi-surface.py"
MANIFEST = ROOT / "scripts" / "cabi-surface.json"


def run(*arguments: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [sys.executable, str(GENERATOR), *arguments],
        cwd=ROOT,
        check=False,
        capture_output=True,
        text=True,
    )


def mutation(name: str, mutate: Callable[[dict[str, Any]], None]) -> None:
    document = json.loads(MANIFEST.read_text(encoding="utf-8"))
    mutate(document)
    with tempfile.TemporaryDirectory() as directory:
        path = Path(directory) / "cabi-surface.json"
        path.write_text(json.dumps(document), encoding="utf-8")
        result = run("--validate", "--manifest", str(path))
    if result.returncode == 0:
        raise AssertionError(f"{name} unexpectedly passed")
    print(f"PASS {name}\n{result.stderr.strip()}")


def test_extra_export() -> None:
    def mutate(document: dict[str, Any]) -> None:
        row = dict(document["functions"][0])
        row["symbol"] = "hew_cabi_extra_export"
        document["functions"].append(row)

    mutation("extra export fails", mutate)


def test_omitted_static() -> None:
    def mutate(document: dict[str, Any]) -> None:
        document["statics"].pop()

    mutation("omitted static fails", mutate)


def test_corrupted_signature() -> None:
    def mutate(document: dict[str, Any]) -> None:
        document["functions"][0]["signature"]["native"] = "fn corrupted()"

    mutation("corrupted signature fails", mutate)


def test_release_on_unmeasured() -> None:
    def mutate(document: dict[str, Any]) -> None:
        document["functions"][0]["release_symbol"] = "hew_string_drop"

    mutation("release symbol on unmeasured row fails", mutate)


def test_export_attributes_on_either_side_of_no_mangle() -> None:
    spec = importlib.util.spec_from_file_location("generate_cabi_surface", GENERATOR)
    assert spec is not None and spec.loader is not None
    generator = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(generator)
    source = """
#[cfg(not(target_arch = "wasm32"))]
#[no_mangle]
pub extern "C" fn hew_cfg_before() {}

#[no_mangle]
#[cfg(not(target_arch = "wasm32"))]
pub extern "C" fn hew_cfg_after() {}

#[unsafe(no_mangle)]
/* An intervening comment is part of the attribute list's trivia. */
#[cfg(
    not(target_arch = "wasm32")
)]
pub extern "C" fn hew_unsafe_no_mangle() {}

#[cfg_attr(target_arch = "wasm32", unsafe(no_mangle))]
pub extern "C" fn hew_cfg_attr() {}

#[cfg(not(target_arch = "wasm32"))] /* This cfg belongs to the private function. */
fn private() {}
/* This comment begins a different declaration. */
#[no_mangle]
pub extern "C" fn hew_after_private() {}
"""
    sources = ((ROOT / "hew-runtime/src/lib.rs", source),)
    with patch.object(generator, "source_files", return_value=sources):
        exports = generator.function_source()
    assert set(exports["native"]) == {
        "hew_after_private",
        "hew_cfg_before",
        "hew_cfg_after",
        "hew_unsafe_no_mangle",
    }
    assert set(exports["wasm32-wasip1"]) == {"hew_after_private", "hew_cfg_attr"}

    generator.function_source.cache_clear()
    exports = generator.function_source()
    for symbol in ("hew_gen_coro_destroy", "hew_pid_set_local_node"):
        assert symbol in exports["native"], symbol
        assert symbol not in exports["wasm32-wasip1"], symbol
    print("PASS outer attributes determine WASI export availability")


def main() -> int:
    test_extra_export()
    test_omitted_static()
    test_corrupted_signature()
    test_release_on_unmeasured()
    test_export_attributes_on_either_side_of_no_mangle()
    result = run("--check")
    if result.returncode:
        raise AssertionError(result.stderr)
    print("PASS generated manifest and C header compile")
    return 0


if __name__ == "__main__":
    try:
        raise SystemExit(main())
    except AssertionError as error:
        print(f"FAIL: {error}", file=sys.stderr)
        raise SystemExit(1) from error
