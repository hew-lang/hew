#!/usr/bin/env python3
"""Counterfactual and unit tests for scripts/check-architecture-contracts.py."""

from __future__ import annotations

import importlib.util
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def load_module():
    spec = importlib.util.spec_from_file_location(
        "check_architecture_contracts",
        ROOT / "scripts/check-architecture-contracts.py",
    )
    assert spec is not None and spec.loader is not None
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


mod = load_module()


def write(root: Path, rel: str, content: str) -> None:
    target = root / rel
    target.parent.mkdir(parents=True, exist_ok=True)
    target.write_text(content, encoding="utf-8")


def test_crate_dag_rejects_reverse_dependency() -> None:
    with tempfile.TemporaryDirectory(prefix="hew-arch-dag-") as tmp:
        root = Path(tmp)
        for crate in mod.FORBIDDEN_CRATE_DEPS:
            write(root, f"{crate}/Cargo.toml", f'[package]\nname = "{crate}"\n')
        assert mod.check_crate_dag(root) == []

        # Introduce forbidden reverse edge: hew-codegen-rs -> hew-hir and hew-types -> hew-mir
        write(
            root,
            "hew-codegen-rs/Cargo.toml",
            '[package]\nname = "hew-codegen-rs"\n[dependencies]\nhew-hir = { path = "../hew-hir" }\n',
        )
        write(
            root,
            "hew-types/Cargo.toml",
            '[package]\nname = "hew-types"\n[dependencies]\nhew-mir = { path = "../hew-mir" }\n',
        )
        errors = mod.check_crate_dag(root)
        assert len(errors) == 2, errors
        assert any("hew-codegen-rs" in e and "hew-hir" in e for e in errors), errors
        assert any("hew-types" in e and "hew-mir" in e for e in errors), errors


def test_workspace_versions_rejects_hardcoded_version() -> None:
    with tempfile.TemporaryDirectory(prefix="hew-arch-ver-") as tmp:
        root = Path(tmp)
        write(root, "Cargo.toml", '[workspace]\nmembers = ["a", "b"]\n')
        write(root, "a/Cargo.toml", '[package]\nname = "a"\nversion.workspace = true\n')
        write(root, "b/Cargo.toml", '[package]\nname = "b"\nversion = "0.1.0"\n')
        errors = mod.check_workspace_versions(root)
        assert len(errors) == 1, errors
        assert "b/Cargo.toml" in errors[0], errors


def test_system_lane_provenance_catches_direct_and_transitive_leak() -> None:
    with tempfile.TemporaryDirectory(prefix="hew-arch-syslane-") as tmp:
        root = Path(tmp)
        write(
            root,
            "scripts/runtime-export-classification.toml",
            'stable = ["hew_safe_op", "hew_bad_direct", "hew_bad_transitive", "hew_actor_spawn"]\n'
            'non-declarable = ["hew_mailbox_free"]\n',
        )
        write(
            root,
            "hew-runtime/src/sample.rs",
            """
pub extern "C" fn hew_safe_op() { helper_clean(); }
fn helper_clean() {}

pub extern "C" fn hew_bad_direct() { hew_mailbox_free(); }

pub extern "C" fn hew_bad_transitive() { hop1(); }
fn hop1() { hop2(); }
fn hop2() { hew_actor_free(); }

// Allowlisted tracked-actor spawn constructor:
pub extern "C" fn hew_actor_spawn() { hew_mailbox_new(); }
""",
        )
        errors = mod.check_system_lane_provenance(root)
        assert len(errors) == 2, errors
        assert any("hew_bad_direct" in e and "hew_mailbox_free" in e for e in errors), (
            errors
        )
        assert any(
            "hew_bad_transitive" in e and "hop1 -> hop2 -> hew_actor_free" in e
            for e in errors
        ), errors


def test_stdlib_contract_catches_surface_violations() -> None:
    with tempfile.TemporaryDirectory(prefix="hew-arch-std-") as tmp:
        root = Path(tmp)
        write(
            root,
            "std/good.hew",
            """
pub fn add(a: i64, b: i64) -> i64 {
    var total = a + b;
    total
}
pub fn close(consume self) {}
""",
        )
        assert mod.check_stdlib_contract(root) == []

        write(
            root,
            "std/bad.hew",
            """
pub fn bad_int(x: int) -> i64 {
    let mut y = x;
    y
}
pub fn free(consume self) {}
pub fn close(self) -> i64 { 0 }
""",
        )
        errors = mod.check_stdlib_contract(root)
        assert len(errors) == 5, errors
        assert any("int`/`uint" in e for e in errors), errors
        assert any("let mut" in e for e in errors), errors
        assert any("pub fn free" in e for e in errors), errors
        assert any("consume self" in e for e in errors), errors
        assert any("return unit" in e for e in errors), errors

        # Ignored `.hew/` cache directories (and any files inside them) must not
        # fail the `*.hew` scan with IsADirectoryError.
        (root / "examples/generate/jsonschema/.hew/cache").mkdir(parents=True)
        write(
            root,
            "examples/generate/jsonschema/.hew/cached.hew",
            "fn f() { let mut x = 1; }\n",
        )
        assert len(mod.check_stdlib_contract(root)) == 5


def test_shortcut_comments_require_why_when_what() -> None:
    with tempfile.TemporaryDirectory(prefix="hew-arch-shim-") as tmp:
        root = Path(tmp)
        write(
            root,
            "hew-types/src/lib.rs",
            """
// TRANSITION: WHY temporary bridge. WHEN new lowering lands. WHAT remove bridge.
fn good() {}

// SHIM: quick workaround for now
fn bad() {}

/// TRANSITION(P9): missing clauses in doc comment
fn bad_doc() {}
""",
        )
        errors = mod.check_shortcut_comments(root)
        assert len(errors) == 2, errors
        assert all("WHY, WHEN, WHAT" in e for e in errors), errors


def test_doc_code_fidelity_catches_version_and_path_drift() -> None:
    with tempfile.TemporaryDirectory(prefix="hew-arch-doc-") as tmp:
        root = Path(tmp)
        write(root, "hew-runtime/src/envelope.rs", "pub const WIRE_VERSION: u8 = 13;\n")
        write(root, "hew-runtime/schemas/envelope.cddl", "wire-version = 12\n")
        write(
            root,
            "docs/diagrams.md",
            'CF --> CV["version (key 1) = 2"]\nSee `hew-runtime/src/missing_mod.rs`.\n',
        )
        write(
            root,
            "docs/specs/HEW-WIRE-FORMAT-DOCTRINE.md",
            "- `version` is fixed at `10`.\nWire version 11 carries a service-request map.\n",
        )
        for const_name, rel_path in mod.DIAGRAM_CONSTANTS:
            existing = (
                (root / rel_path).read_text() if (root / rel_path).exists() else ""
            )
            write(root, rel_path, existing + f"pub const {const_name}: usize = 1;\n")
        errors = mod.check_doc_code_fidelity(root)
        assert any("envelope.cddl" in e for e in errors), errors
        assert any("diagrams.md" in e and "version (key 1) = 2" in e for e in errors), (
            errors
        )
        assert any("HEW-WIRE-FORMAT-DOCTRINE.md" in e and "10" in e for e in errors), (
            errors
        )
        assert any("HEW-WIRE-FORMAT-DOCTRINE.md" in e and "11" in e for e in errors), (
            errors
        )
        assert any("missing_mod.rs" in e for e in errors), errors


def test_cross_lang_abi_tables_catches_drift() -> None:
    with tempfile.TemporaryDirectory(prefix="hew-arch-abi-") as tmp:
        root = Path(tmp)
        write(
            root,
            "hew-cabi/src/host_error.rs",
            "pub enum HostStatus {\n    Ok = 0,\n    InvalidUtf8 = 1,\n}\n",
        )
        write(
            root,
            "hew-cabi/include/hew_host.h",
            "#define HEW_OK INT32_C(0)\n#define HEW_INVALID_UTF8 INT32_C(99)\n",
        )
        write(
            root,
            "hew-std/src/websocket.rs",
            "const RECV_TEXT: i32 = 0;\nconst WS_TIMED_OUT: i64 = -2;\n",
        )
        write(
            root,
            "std/net/websocket/websocket.hew",
            "const RECV_TEXT: i32 = 5;\nconst WS_TIMED_OUT: i64 = -2;\n",
        )
        write(
            root,
            "hew-std/src/tls.rs",
            "const TLS_STATUS_OK: i32 = 0;\nconst TLS_CONNECT_OS: c_int = 3;\n",
        )
        write(
            root,
            "std/net/tls/tls.hew",
            "const TLS_STATUS_OK: i32 = 0;\nconst TLS_CONNECT_OS: i32 = 9;\n",
        )
        write(
            root,
            "hew-runtime/src/stream_error.rs",
            "pub const IO_ERROR_KIND_TIMED_OUT: i32 = 4;\n"
            "pub const IO_ERROR_KIND_CANCELLED: i32 = 7;\n"
            "pub const IO_ERROR_KIND_CONNECTION_REFUSED: i32 = 8;\n"
            "pub const IO_ERROR_KIND_ADDRESS_IN_USE: i32 = 9;\n"
            "pub const IO_ERROR_KIND_ADDRESS_NOT_AVAILABLE: i32 = 10;\n",
        )
        write(
            root,
            "std/net/net.hew",
            "const IO_ERROR_KIND_TIMED_OUT: i32 = 4;\n"
            "const IO_ERROR_KIND_CANCELLED: i32 = 7;\n"
            "const IO_ERROR_KIND_CONNECTION_REFUSED: i32 = 99;\n"
            "const IO_ERROR_KIND_ADDRESS_IN_USE: i32 = 9;\n"
            "const IO_ERROR_KIND_ADDRESS_NOT_AVAILABLE: i32 = 10;\n",
        )
        write(
            root,
            "hew-std/src/quic.rs",
            "pub const HEW_QUIC_ERR_ABSENT_HANDLE: c_int = -3;\n"
            "pub const HEW_QUIC_ERR_CANCELLED: c_int = -4;\n",
        )
        write(
            root,
            "std/net/quic/quic.hew",
            "const QUIC_ABSENT_HANDLE: i64 = 0 - 3;\n"
            "const QUIC_CANCELLED: i64 = 0 - 9;\n",
        )
        errors = mod.check_cross_lang_abi_tables(root)
        assert any("HostStatus::InvalidUtf8" in e for e in errors), errors
        assert any("RECV_TEXT" in e for e in errors), errors
        assert any("TLS_CONNECT_OS" in e for e in errors), errors
        assert any("IO_ERROR_KIND_CONNECTION_REFUSED" in e for e in errors), errors
        assert any("QUIC_CANCELLED" in e for e in errors), errors


def main() -> None:
    test_crate_dag_rejects_reverse_dependency()
    test_workspace_versions_rejects_hardcoded_version()
    test_system_lane_provenance_catches_direct_and_transitive_leak()
    test_stdlib_contract_catches_surface_violations()
    test_shortcut_comments_require_why_when_what()
    test_doc_code_fidelity_catches_version_and_path_drift()
    test_cross_lang_abi_tables_catches_drift()
    print("architecture contracts counterfactual tests: PASS")


if __name__ == "__main__":
    main()
