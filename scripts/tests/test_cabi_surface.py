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
        target = next(
            row for row in document["functions"] if row["ownership"] == "unmeasured"
        )
        target["release_symbol"] = "hew_string_drop"

    mutation("release symbol on unmeasured row fails", mutate)


def test_corrupted_measured_ownership() -> None:
    def mutate(document: dict[str, Any]) -> None:
        target = next(
            row for row in document["functions"] if isinstance(row["ownership"], dict)
        )
        target["ownership"] = "unmeasured"

    mutation("corrupted measured ownership fails", mutate)


def _load_generator() -> Any:
    spec = importlib.util.spec_from_file_location("generate_cabi_surface", GENERATOR)
    assert spec is not None and spec.loader is not None
    generator = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(generator)
    return generator


def test_unclassified_export_fails_closed() -> None:
    generator = _load_generator()
    classes, ownership = generator.classification_and_ownership()
    trimmed = dict(classes)
    removed = next(iter(sorted(trimmed)))
    trimmed.pop(removed)
    with patch.object(
        generator,
        "classification_and_ownership",
        return_value=(trimmed, ownership),
    ):
        try:
            generator.expected_manifest()
        except ValueError as error:
            assert "unclassified live exports" in str(error), str(error)
            assert removed in str(error), str(error)
        else:
            raise AssertionError("unclassified live export unexpectedly succeeded")
    print("PASS unclassified live export fails closed")


def test_dead_classified_export_fails_closed() -> None:
    generator = _load_generator()
    classes, ownership = generator.classification_and_ownership()
    augmented = dict(classes)
    augmented["hew_ghost_dead_export_selftest"] = "stable"
    with patch.object(
        generator,
        "classification_and_ownership",
        return_value=(augmented, ownership),
    ):
        try:
            generator.expected_manifest()
        except ValueError as error:
            assert "dead or non-exported symbols" in str(error), str(error)
            assert "hew_ghost_dead_export_selftest" in str(error), str(error)
        else:
            raise AssertionError("dead classified export unexpectedly succeeded")
    print("PASS dead classified export fails closed")


def test_manifest_projects_real_classification_and_ownership() -> None:
    document = json.loads(MANIFEST.read_text(encoding="utf-8"))
    unclassified = [
        row["symbol"]
        for row in document["functions"]
        if row["classification"] == "unclassified-stdlib"
    ]
    assert not unclassified, f"unexpected unclassified-stdlib rows: {unclassified[:5]}"
    by_symbol = {row["symbol"]: row for row in document["functions"]}
    for symbol, release in [
        ("hew_string_trim", "hew_string_drop"),
        ("hew_string_replace", "hew_string_drop"),
        ("hew_vec_join_str", "hew_string_drop"),
        ("hew_vec_clone", "hew_vec_free"),
        ("hew_vec_clone_owned", "hew_vec_free_owned"),
    ]:
        ownership = by_symbol[symbol]["ownership"]
        assert isinstance(ownership, dict), (symbol, ownership)
        assert ownership["result"] == "retained", (symbol, ownership)
        assert ownership["release_symbol"] == release, (symbol, ownership)
        assert ownership["result_retention"] == "shared-refcount", (symbol, ownership)
    lower_ownership = by_symbol["hew_string_to_lowercase"]["ownership"]
    assert isinstance(lower_ownership, dict), lower_ownership
    assert lower_ownership["result"] == "fresh", lower_ownership
    assert lower_ownership["release_symbol"] == "hew_string_drop", lower_ownership
    assert lower_ownership["result_retention"] == "transferred", lower_ownership
    for name, params in [
        ("append", ["consume", "borrow"]),
        ("push", ["consume", "borrow"]),
        ("clear", ["consume"]),
    ]:
        update = by_symbol[f"hew_string_{name}"]["ownership"]
        assert update["params"] == params, update
        assert update["result"] == "owned", update
        assert update["release_symbol"] == "hew_string_drop", update

    scalar = by_symbol["hew_string_get"]["ownership"]
    assert scalar["params"] == ["borrow", "borrow"], scalar
    assert scalar["result"] == "none", scalar
    for name in ["get_range", "slice_range"]:
        span = by_symbol[f"hew_string_{name}"]["ownership"]
        assert span["params"] == ["borrow"] * 5, span
        assert span["result"] == "fresh", span
        assert span["release_symbol"] == "hew_string_drop", span

    sink = by_symbol["hew_sink_clone"]["ownership"]
    assert sink["params"] == ["borrow", "borrow"], sink
    element = by_symbol["hew_vec_get_str"]["ownership"]
    assert element["result"] == "retained", element
    assert element["result_retention"] == "shared-refcount", element
    print("PASS manifest classifies all live exports and projects ownership contracts")


def test_export_attributes_on_either_side_of_no_mangle() -> None:
    generator = _load_generator()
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
    sources = ((ROOT / "runtime/hew-runtime/src/lib.rs", source),)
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
    for symbol in ("hew_pid", "hew_checked_tcp_listen"):
        assert symbol in exports["native"], symbol
        assert symbol not in exports["wasm32-wasip1"], symbol
    print("PASS outer attributes determine WASI export availability")


def main() -> int:
    test_extra_export()
    test_omitted_static()
    test_corrupted_signature()
    test_release_on_unmeasured()
    test_corrupted_measured_ownership()
    test_unclassified_export_fails_closed()
    test_dead_classified_export_fails_closed()
    test_manifest_projects_real_classification_and_ownership()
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
