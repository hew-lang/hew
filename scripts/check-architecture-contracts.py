#!/usr/bin/env python3
"""Enforce architectural, ABI provenance, stdlib, shortcut-comment, and doc-fidelity contracts.

Replaces unstructured prose rules from AGENTS.md, CONTRIBUTING.md,
docs/internal/*.md, docs/stdlib-style-contract.md, and docs/diagrams.md with
executable checks wired into `make lint`.
"""

from __future__ import annotations

import argparse
import re
import sys
import tomllib
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

from lib.runtime_classification import load_document  # noqa: E402

# Non-dev [dependencies] boundary table across workspace crates.
# Each entry maps a workspace crate to the set of sibling `hew-*` crates it MUST NOT
# depend on in production ([dependencies]).
_COMPILER_AND_ABOVE = {
    "hew-lexer",
    "hew-parser",
    "hew-expand",
    "hew-types",
    "hew-hir",
    "hew-sir",
    "hew-mir",
    "hew-wasm-ir",
    "hew-codegen-wasm",
    "hew-codegen",
    "hew-compile",
    "hew-browser-compiler",
    "hew-runtime",
    "hew-std",
    "hew-native",
    "hew-cli",
    "hew-lsp",
    "hew-analysis",
    "hew-wasm",
    "hew-pkg",
}

FORBIDDEN_CRATE_DEPS: dict[str, set[str]] = {
    # Zero-internal-dep foundation crates
    "hew-lexer": _COMPILER_AND_ABOVE - {"hew-lexer"},
    "hew-cabi": _COMPILER_AND_ABOVE,
    "hew-codec": _COMPILER_AND_ABOVE,
    "hew-debug-abi": _COMPILER_AND_ABOVE,
    "hew-auth": _COMPILER_AND_ABOVE,
    "hew-signature": _COMPILER_AND_ABOVE,
    "hew-calendar": _COMPILER_AND_ABOVE,
    "hew-observe-protocol": _COMPILER_AND_ABOVE,
    "hew-supervision": _COMPILER_AND_ABOVE,
    "hew-capability-gen": _COMPILER_AND_ABOVE,
    "hew-parity-gen": _COMPILER_AND_ABOVE,
    "hew-testutil": _COMPILER_AND_ABOVE,
    # Compiler IR ladder
    "hew-parser": {
        "hew-expand",
        "hew-types",
        "hew-hir",
        "hew-sir",
        "hew-mir",
        "hew-codegen",
        "hew-compile",
        "hew-runtime",
        "hew-std",
        "hew-native",
        "hew-cli",
        "hew-lsp",
        "hew-analysis",
        "hew-wasm",
    },
    "hew-expand": {
        "hew-types",
        "hew-hir",
        "hew-sir",
        "hew-mir",
        "hew-codegen",
        "hew-compile",
        "hew-runtime",
        "hew-std",
        "hew-native",
        "hew-cli",
        "hew-lsp",
        "hew-analysis",
        "hew-wasm",
    },
    "hew-types": {
        "hew-expand",
        "hew-hir",
        "hew-sir",
        "hew-mir",
        "hew-codegen",
        "hew-compile",
        "hew-runtime",
        "hew-std",
        "hew-native",
        "hew-cli",
        "hew-lsp",
        "hew-analysis",
        "hew-wasm",
    },
    "hew-hir": {
        "hew-sir",
        "hew-mir",
        "hew-codegen",
        "hew-compile",
        "hew-runtime",
        "hew-std",
        "hew-native",
        "hew-cli",
        "hew-lsp",
        "hew-wasm",
    },
    "hew-sir": {
        "hew-mir",
        "hew-codegen",
        "hew-compile",
        "hew-runtime",
        "hew-std",
        "hew-native",
        "hew-cli",
        "hew-lsp",
        "hew-wasm",
    },
    "hew-mir": {
        "hew-hir",
        "hew-codegen",
        "hew-compile",
        "hew-runtime",
        "hew-std",
        "hew-native",
        "hew-cli",
        "hew-lsp",
        "hew-wasm",
    },
    "hew-compile": {
        "hew-codegen",
        "hew-runtime",
        "hew-std",
        "hew-native",
        "hew-cli",
        "hew-lsp",
        "hew-wasm",
    },
    "hew-codegen": {
        "hew-hir",
        "hew-sir",
        "hew-compile",
        "hew-std",
        "hew-native",
        "hew-cli",
        "hew-lsp",
        "hew-wasm",
    },
    # The browser back end: the builder knows no compiler crate, and the second
    # compilation of the lowering never reaches LLVM.
    "hew-wasm-ir": _COMPILER_AND_ABOVE - {"hew-wasm-ir"},
    "hew-codegen-wasm": {
        "hew-hir",
        "hew-sir",
        "hew-codegen",
        "hew-compile",
        "hew-runtime",
        "hew-std",
        "hew-native",
        "hew-cli",
        "hew-lsp",
        "hew-wasm",
        "hew-browser-compiler",
    },
    # Runtime and stdlib boundary
    "hew-runtime": {
        "hew-lexer",
        "hew-parser",
        "hew-expand",
        "hew-types",
        "hew-hir",
        "hew-sir",
        "hew-mir",
        "hew-codegen",
        "hew-compile",
        "hew-std",
        "hew-native",
        "hew-cli",
        "hew-lsp",
        "hew-analysis",
        "hew-wasm",
    },
    "hew-std": {
        "hew-lexer",
        "hew-parser",
        "hew-expand",
        "hew-types",
        "hew-hir",
        "hew-sir",
        "hew-mir",
        "hew-codegen",
        "hew-compile",
        "hew-native",
        "hew-cli",
        "hew-lsp",
        "hew-analysis",
        "hew-wasm",
    },
    "hew-native": {
        "hew-lexer",
        "hew-parser",
        "hew-expand",
        "hew-types",
        "hew-hir",
        "hew-sir",
        "hew-mir",
        "hew-codegen",
        "hew-compile",
        "hew-cli",
        "hew-lsp",
        "hew-analysis",
        "hew-wasm",
    },
    # Editor, browser, tooling and observability crates
    "hew-analysis": {
        "hew-lsp",
        "hew-hir",
        "hew-sir",
        "hew-mir",
        "hew-codegen",
        "hew-compile",
        "hew-runtime",
        "hew-std",
        "hew-native",
        "hew-cli",
        "hew-wasm",
    },
    "hew-lsp": {
        "hew-sir",
        "hew-mir",
        "hew-codegen",
        "hew-runtime",
        "hew-std",
        "hew-native",
        "hew-cli",
        "hew-wasm",
    },
    "hew-pkg": {
        "hew-hir",
        "hew-sir",
        "hew-mir",
        "hew-codegen",
        "hew-runtime",
        "hew-std",
        "hew-native",
        "hew-cli",
        "hew-lsp",
        "hew-wasm",
    },
    "hew-wasm": {
        "hew-codegen",
        "hew-runtime",
        "hew-std",
        "hew-native",
        "hew-cli",
        "hew-lsp",
    },
    "hew-observe": _COMPILER_AND_ABOVE,
    "hew-live": _COMPILER_AND_ABOVE,
    "hew-symbolize": _COMPILER_AND_ABOVE,
    "xtask": {
        "hew-codegen",
        "hew-runtime",
        "hew-std",
        "hew-native",
        "hew-cli",
        "hew-lsp",
    },
}

# System-lane primitives from docs/internal/runtime-export-classification.md.
# No `stable` or `stable-stdlib` symbol may be one of these OR transitively
# call one of them unless explicitly listed in SYSTEM_LANE_ALLOWLIST.
SYSTEM_LANE_PRIMITIVES: set[str] = {
    "hew_mailbox_send_sys",
    "hew_mailbox_try_recv_sys",
    "hew_mailbox_sys_len",
    "hew_mailbox_has_messages",
    "hew_mailbox_free",
    "hew_mailbox_try_recv",
    "hew_mailbox_new",
    "hew_mailbox_new_bounded",
    "hew_mailbox_new_coalesce",
    "hew_mailbox_new_with_policy",
    "hew_actor_set_sys_dispatch",
    "hew_actor_trap",
    "hew_actor_free",
    "hew_actor_link",
    "hew_actor_monitor",
    "hew_local_pid_link",
    "hew_local_pid_monitor",
}

# Audited exceptions documented in docs/internal/runtime-export-classification.md:
# - Tracked-actor spawn constructors allocate a runtime-owned mailbox (never stranded).
# - Authenticated supervisor teardown reclaims child actors through runtime ownership.
SYSTEM_LANE_ALLOWLIST: dict[str, set[str]] = {
    "hew_actor_spawn": {"hew_mailbox_new"},
    "hew_supervisor_stop": {"hew_actor_free"},
}

AUDITED_REFERENCE_DOCS: tuple[str, ...] = (
    "CONTRIBUTING.md",
    "COMMIT_STYLE.md",
    "rules/README.md",
    "docs/internal/engineering-invariants.md",
    "docs/internal/allocation-boundaries.md",
    "docs/internal/runtime-export-classification.md",
    "docs/internal/runtime-ownership-table.md",
    "docs/internal/versioning.md",
    "docs/stdlib-style-contract.md",
    "docs/diagrams.md",
)

# Runtime constants asserted against docs/diagrams.md table rows.
DIAGRAM_CONSTANTS: tuple[tuple[str, str], ...] = (
    ("HEW_MSG_BUDGET", "runtime/hew-runtime/src/actor/mod.rs"),
    ("SAFEPOINT_BUDGET", "compiler/hew-sir/src/lib.rs"),
    ("HEW_MAX_WORKERS", "runtime/hew-runtime/src/actor/mod.rs"),
    ("MAX_CONNS", "runtime/hew-runtime/src/transport.rs"),
    ("MAX_FRAME_SIZE", "runtime/hew-runtime/src/transport.rs"),
    ("PARK_TIMEOUT", "runtime/hew-runtime/src/scheduler.rs"),
)


def _strip_rust_comments_and_strings(src: str) -> str:
    src = re.sub(r"/\*.*?\*/", " ", src, flags=re.S)
    src = re.sub(r"//[^\n]*", " ", src)
    src = re.sub(r'"(?:\\.|[^"\\])*"', '""', src)
    return src


def _balanced_brace_end(clean: str, open_pos: int) -> int:
    depth = 0
    for idx in range(open_pos, len(clean)):
        if clean[idx] == "{":
            depth += 1
        elif clean[idx] == "}":
            depth -= 1
            if depth == 0:
                return idx
    return open_pos


def _extract_fn_calls(runtime_src: Path) -> dict[str, set[str]]:
    """Build a static call graph over free functions and `impl` methods in runtime/hew-runtime/src."""
    fn_bodies: dict[str, set[str]] = {}
    impl_methods_by_name: dict[str, set[str]] = {}
    fn_re = re.compile(
        r'^[ \t]*(?:pub(?:\([^)]*\))?\s+)?(?:const\s+)?(?:unsafe\s+)?(?:extern\s+"[^"]*"\s+)?'
        r"fn\s+([a-zA-Z_][a-zA-Z0-9_]*)\s*(?:<[^>]*>)?\s*\(",
        re.M,
    )
    impl_re = re.compile(
        r"\bimpl(?:\s*<[^>]*>)?\s+(?:[a-zA-Z0-9_:<>,\s]+\s+for\s+)?([A-Z][a-zA-Z0-9_]*)[^{;]*\{"
    )

    for path in sorted(runtime_src.rglob("*.rs")):
        rel = path.as_posix()
        if (
            "/tests/" in rel
            or path.name.endswith("_test.rs")
            or path.name == "tests.rs"
            # A diagnostic feature that no published build turns on.
            or path.name == "stall_dump.rs"
        ):
            continue
        text = path.read_text(encoding="utf-8", errors="replace")
        cfg_test = re.search(r"#\[cfg\(test\)\]\s*mod\s+tests\b", text)
        if cfg_test:
            text = text[: cfg_test.start()]
        clean = _strip_rust_comments_and_strings(text)

        impl_blocks: list[tuple[int, int, str]] = []
        for match in impl_re.finditer(clean):
            start = match.end() - 1
            impl_blocks.append(
                (start, _balanced_brace_end(clean, start), match.group(1))
            )

        def enclosing_type(pos: int) -> str | None:
            for start, end, ty in impl_blocks:
                if start < pos < end:
                    return ty
            return None

        for match in fn_re.finditer(clean):
            raw_name = match.group(1)
            ty = enclosing_type(match.start())
            key = f"{ty}::{raw_name}" if ty else raw_name
            brace = clean.find("{", match.end())
            semi = clean.find(";", match.end())
            if brace == -1 or (semi != -1 and semi < brace):
                continue
            end = _balanced_brace_end(clean, brace)
            body = clean[brace : end + 1]
            calls: set[str] = set()
            # Associated calls: `Type::func(` or `Self::func(`.
            for m in re.finditer(
                r"\b([A-Z][a-zA-Z0-9_]*)::([a-zA-Z_][a-zA-Z0-9_]*)\s*(?:::<[^>]*>)?\s*\(",
                body,
            ):
                target_ty, target_fn = m.group(1), m.group(2)
                if target_ty == "Self" and ty:
                    target_ty = ty
                calls.add(f"{target_ty}::{target_fn}")
            # Free calls not preceded by `.` or `::`.
            for m in re.finditer(
                r"(?<![.:])\b([a-z_][a-zA-Z0-9_]*)\s*(?:::<[^>]*>)?\s*\(", body
            ):
                calls.add(m.group(1))
            # Module-qualified free calls: `mod::func(`.
            for m in re.finditer(
                r"\b[a-z_][a-zA-Z0-9_]*::([a-z_][a-zA-Z0-9_]*)\s*(?:::<[^>]*>)?\s*\(",
                body,
            ):
                calls.add(m.group(1))
            # Direct `self.method(` calls inside an `impl` block.
            if ty:
                for m in re.finditer(
                    r"\bself\.([a-z_][a-zA-Z0-9_]*)\s*(?:::<[^>]*>)?\s*\(", body
                ):
                    calls.add(f"{ty}::{m.group(1)}")
            # Receiver `.method(` calls resolved when unambiguously owned.
            for m in re.finditer(
                r"\.([a-z_][a-zA-Z0-9_]*)\s*(?:::<[^>]*>)?\s*\(", body
            ):
                calls.add(f".{m.group(1)}")
            fn_bodies.setdefault(key, set()).update(calls)
            if ty:
                impl_methods_by_name.setdefault(raw_name, set()).add(key)

    for key, calls in list(fn_bodies.items()):
        resolved: set[str] = set()
        for call in calls:
            if call.startswith("."):
                owners = impl_methods_by_name.get(call[1:], set())
                if len(owners) == 1:
                    resolved.update(owners)
            else:
                resolved.add(call)
        fn_bodies[key] = resolved

    return fn_bodies


def crate_directory(root: Path, crate: str) -> Path:
    return next(root.glob(f"*/{crate}"), root / crate)


def check_crate_dag(root: Path) -> list[str]:
    """Verify non-dev [dependencies] respect the compiler IR ladder and runtime boundaries."""
    errors: list[str] = []
    for crate, forbidden in sorted(FORBIDDEN_CRATE_DEPS.items()):
        manifest = crate_directory(root, crate) / "Cargo.toml"
        if not manifest.exists():
            errors.append(
                f"crate-dag: expected workspace crate manifest missing: {manifest}"
            )
            continue
        data = tomllib.loads(manifest.read_text(encoding="utf-8"))
        deps: set[str] = set()
        deps.update(data.get("dependencies", {}).keys())
        for target_cfg in data.get("target", {}).values():
            if isinstance(target_cfg, dict):
                deps.update(target_cfg.get("dependencies", {}).keys())
        violations = sorted(deps & forbidden)
        for dep in violations:
            errors.append(
                f"crate-dag: {crate}/Cargo.toml must not depend on `{dep}` "
                f"(violates compiler IR ladder / layer boundary)"
            )
    return errors


def check_workspace_versions(root: Path) -> list[str]:
    """Verify every workspace member inherits version.workspace = true."""
    errors: list[str] = []
    ws_manifest = root / "Cargo.toml"
    ws = tomllib.loads(ws_manifest.read_text(encoding="utf-8"))
    for member in ws.get("workspace", {}).get("members", []):
        manifest = root / member / "Cargo.toml"
        if not manifest.exists():
            errors.append(f"workspace-versions: missing member Cargo.toml: {member}")
            continue
        data = tomllib.loads(manifest.read_text(encoding="utf-8"))
        ver = data.get("package", {}).get("version")
        if ver != {"workspace": True}:
            errors.append(
                f"workspace-versions: {member}/Cargo.toml must declare "
                f"`version.workspace = true`, found {ver!r}"
            )
    return errors


def check_system_lane_provenance(root: Path) -> list[str]:
    """Verify no `stable` runtime export directly or transitively reaches system-lane primitives."""
    errors: list[str] = []
    classification = root / "scripts/runtime-export-classification.toml"
    generated = root / "scripts/generated-runtime-declarations.toml"
    doc = load_document(classification, generated if generated.exists() else None)
    stable = set(doc.get("stable", [])) | set(doc.get("stable-stdlib", []))
    fn_bodies = _extract_fn_calls(root / "runtime/hew-runtime/src")

    def shortest_path(start: str) -> list[str] | None:
        if start in SYSTEM_LANE_PRIMITIVES:
            return [start]
        visited = {start}
        queue: list[tuple[str, list[str]]] = [(start, [start])]
        while queue:
            cur, path = queue.pop(0)
            for nxt in sorted(fn_bodies.get(cur, ())):
                if nxt in SYSTEM_LANE_PRIMITIVES:
                    return [*path, nxt]
                if nxt not in visited and nxt in fn_bodies:
                    visited.add(nxt)
                    queue.append((nxt, [*path, nxt]))
        return None

    for sym in sorted(stable):
        path = shortest_path(sym)
        if path is None:
            continue
        sink = path[-1]
        if sink in SYSTEM_LANE_ALLOWLIST.get(sym, set()):
            continue
        errors.append(
            f"system-lane-provenance: stable export `{sym}` reaches privileged "
            f"system-lane primitive `{sink}` via {' -> '.join(path)}"
        )
    return errors


def check_stdlib_contract(root: Path) -> list[str]:
    """Enforce mechanical Hew stdlib surface rules from docs/stdlib-style-contract.md."""
    errors: list[str] = []
    std_dir = root / "std"
    examples_dir = root / "examples"

    # 1. std/**/*.hew surface checks
    if std_dir.exists():
        for path in sorted(std_dir.rglob("*.hew")):
            if not path.is_file() or ".hew" in path.relative_to(root).parts:
                continue
            rel = path.relative_to(root).as_posix()
            lines = path.read_text(encoding="utf-8", errors="replace").splitlines()
            for lineno, raw in enumerate(lines, 1):
                code = raw.split("//", 1)[0]
                if re.search(r"\blet\s+mut\b", code):
                    errors.append(
                        f"stdlib-contract: {rel}:{lineno}: invalid `let mut` in Hew source (use `var`)"
                    )
                if re.search(r"\bpub\s+fn\s+free\s*\(", code):
                    errors.append(
                        f"stdlib-contract: {rel}:{lineno}: manual `pub fn free` violates automatic value cleanup"
                    )
                close_match = re.search(
                    r"\bpub\s+fn\s+close\s*\(([^)]*)\)\s*(->[^{]+)?", code
                )
                if close_match:
                    params = close_match.group(1).strip()
                    ret = (close_match.group(2) or "").strip()
                    if params != "consume self":
                        errors.append(
                            f"stdlib-contract: {rel}:{lineno}: `pub fn close` must take `(consume self)`, found `({params})`"
                        )
                    if ret:
                        errors.append(
                            f"stdlib-contract: {rel}:{lineno}: `pub fn close` must return unit, found `{ret}`"
                        )
                if re.search(r"\bpub\s+fn\b", code):
                    # Check explicit-width integers in single-line pub fn signatures
                    sig_part = code.split("{", 1)[0]
                    if re.search(r"(?::|->)\s*(?:int|uint)\b", sig_part):
                        errors.append(
                            f"stdlib-contract: {rel}:{lineno}: removed alias `int`/`uint` in `pub fn` signature; use explicit width"
                        )

    # 2. examples/**/*.hew must not use invalid `let mut`
    if examples_dir.exists():
        for path in sorted(examples_dir.rglob("*.hew")):
            if not path.is_file() or ".hew" in path.relative_to(root).parts:
                continue
            rel = path.relative_to(root).as_posix()
            for lineno, raw in enumerate(
                path.read_text(encoding="utf-8", errors="replace").splitlines(), 1
            ):
                code = raw.split("//", 1)[0]
                if re.search(r"\blet\s+mut\b", code):
                    errors.append(
                        f"stdlib-contract: {rel}:{lineno}: invalid `let mut` in Hew source (use `var`)"
                    )

    return errors


def check_shortcut_comments(root: Path) -> list[str]:
    """Enforce WHY/WHEN/WHAT clauses on `// SHIM:` and `// TRANSITION:` comments."""
    errors: list[str] = []
    marker_re = re.compile(r"^\s*//[/!]?\s*(SHIM|TRANSITION)(?:\([^)]*\))?\s*:")
    comment_re = re.compile(r"^\s*//[/!]?(.*)$")

    for crate_dir in sorted(root.glob("*/hew-*")):
        src_dir = crate_dir / "src"
        if not src_dir.is_dir():
            continue
        for path in sorted(src_dir.rglob("*.rs")):
            rel = path.relative_to(root).as_posix()
            lines = path.read_text(encoding="utf-8", errors="replace").splitlines()
            i = 0
            while i < len(lines):
                match = marker_re.match(lines[i])
                if not match:
                    i += 1
                    continue
                kind = match.group(1)
                start_line = i + 1
                block_parts: list[str] = []
                while i < len(lines):
                    cm = comment_re.match(lines[i])
                    if not cm:
                        break
                    block_parts.append(cm.group(1))
                    i += 1
                block = " ".join(block_parts)
                missing = [
                    kw
                    for kw in ("WHY", "WHEN", "WHAT")
                    if not re.search(rf"\b{kw}\b", block)
                ]
                if missing:
                    errors.append(
                        f"shortcut-comments: {rel}:{start_line}: `// {kind}:` block "
                        f"missing required clause(s): {', '.join(missing)}"
                    )
    return errors


def _read_wire_version(root: Path) -> int | None:
    envelope_rs = root / "runtime/hew-runtime/src/envelope.rs"
    if not envelope_rs.exists():
        return None
    match = re.search(
        r"pub\s+const\s+WIRE_VERSION\s*:\s*u8\s*=\s*(\d+)\s*;",
        envelope_rs.read_text(encoding="utf-8"),
    )
    return int(match.group(1)) if match else None


def _parse_rust_constant_value(text: str, const_name: str) -> tuple[str, int] | None:
    """Return a normalized (unit, value) tuple for a Rust `const NAME: Ty = expr;`."""
    m = re.search(rf"\bconst\s+{re.escape(const_name)}\s*:\s*[^=]+=\s*([^;]+);", text)
    if not m:
        return None
    expr = m.group(1).strip()
    dur_ms = re.fullmatch(r"Duration::from_millis\((\d[\d_]*)\)", expr)
    if dur_ms:
        return ("ms", int(dur_ms.group(1).replace("_", "")))
    dur_s = re.fullmatch(r"Duration::from_secs\((\d[\d_]*)\)", expr)
    if dur_s:
        return ("ms", int(dur_s.group(1).replace("_", "")) * 1000)
    parts = [part.strip().replace("_", "") for part in expr.split("*")]
    if parts and all(re.fullmatch(r"\d+", part) for part in parts):
        product = 1
        for part in parts:
            product *= int(part)
        return ("int", product)
    return None


def _parse_diagram_constant_value(
    diagrams_text: str, const_name: str
) -> tuple[str, int] | None:
    """Parse a markdown table cell `| `CONST_NAME` | <value> | ... |` from docs/diagrams.md."""
    m = re.search(
        rf"^\|\s*`{re.escape(const_name)}`\s*\|\s*([^|]+?)\s*\|",
        diagrams_text,
        re.M,
    )
    if not m:
        return None
    cell = m.group(1).strip()
    if re.fullmatch(r"\d[\d_]*", cell):
        return ("int", int(cell.replace("_", "")))
    byte_m = re.fullmatch(r"(\d+)\s*(KiB|MiB|GiB)", cell)
    if byte_m:
        scale = {"KiB": 1024, "MiB": 1024 * 1024, "GiB": 1024 * 1024 * 1024}[
            byte_m.group(2)
        ]
        return ("int", int(byte_m.group(1)) * scale)
    ms_m = re.fullmatch(r"(\d+)\s*ms", cell)
    if ms_m:
        return ("ms", int(ms_m.group(1)))
    s_m = re.fullmatch(r"(\d+)\s*s", cell)
    if s_m:
        return ("ms", int(s_m.group(1)) * 1000)
    return None


def check_doc_code_fidelity(root: Path) -> list[str]:
    """Verify tracked architecture/internal docs stay aligned with live source."""
    errors: list[str] = []

    # 1. WIRE_VERSION consistency across envelope.rs, envelope.cddl, diagrams.md, wire doctrine
    wire_version = _read_wire_version(root)
    if wire_version is None:
        errors.append(
            "doc-code-fidelity: could not parse WIRE_VERSION from runtime/hew-runtime/src/envelope.rs"
        )
    else:
        cddl = root / "runtime/hew-runtime/schemas/envelope.cddl"
        if cddl.exists():
            m = re.search(
                r"^\s*wire-version\s*=\s*(\d+)\b",
                cddl.read_text(encoding="utf-8"),
                re.M,
            )
            if not m or int(m.group(1)) != wire_version:
                found = m.group(1) if m else "missing"
                errors.append(
                    f"doc-code-fidelity: runtime/hew-runtime/schemas/envelope.cddl wire-version={found}, "
                    f"expected WIRE_VERSION={wire_version}"
                )

        diagrams = root / "docs/diagrams.md"
        if diagrams.exists():
            text = diagrams.read_text(encoding="utf-8")
            for m in re.finditer(r"version \(key 1\)\s*=\s*(\d+)", text):
                if int(m.group(1)) != wire_version:
                    errors.append(
                        f"doc-code-fidelity: docs/diagrams.md states `version (key 1) = {m.group(1)}`, "
                        f"expected WIRE_VERSION={wire_version}"
                    )
            for m in re.finditer(r"Must equal `(\d+)`", text):
                if int(m.group(1)) != wire_version:
                    errors.append(
                        f"doc-code-fidelity: docs/diagrams.md states `Must equal {m.group(1)}`, "
                        f"expected WIRE_VERSION={wire_version}"
                    )

        doctrine = root / "docs/specs/HEW-WIRE-FORMAT-DOCTRINE.md"
        if doctrine.exists():
            text = doctrine.read_text(encoding="utf-8")
            for m in re.finditer(r"`version` is fixed at `(\d+)`", text):
                if int(m.group(1)) != wire_version:
                    errors.append(
                        f"doc-code-fidelity: docs/specs/HEW-WIRE-FORMAT-DOCTRINE.md states "
                        f"version fixed at {m.group(1)}, expected WIRE_VERSION={wire_version}"
                    )
            for m in re.finditer(r"Wire version (\d+) carries a service-request", text):
                if int(m.group(1)) != wire_version:
                    errors.append(
                        f"doc-code-fidelity: docs/specs/HEW-WIRE-FORMAT-DOCTRINE.md states "
                        f"Wire version {m.group(1)}, expected WIRE_VERSION={wire_version}"
                    )
            for m in re.finditer(r"handshake requires protocol version\s+(\d+)", text):
                if int(m.group(1)) != wire_version:
                    errors.append(
                        f"doc-code-fidelity: docs/specs/HEW-WIRE-FORMAT-DOCTRINE.md states "
                        f"handshake protocol version {m.group(1)}, expected WIRE_VERSION={wire_version}"
                    )

    # 2. Verify documented constants in docs/diagrams.md exist AND match their source values
    diagrams_path = root / "docs/diagrams.md"
    diagrams_text = (
        diagrams_path.read_text(encoding="utf-8", errors="replace")
        if diagrams_path.exists()
        else None
    )
    for const_name, rel_path in DIAGRAM_CONSTANTS:
        src_path = root / rel_path
        if not src_path.exists():
            errors.append(
                f"doc-code-fidelity: cited constant source missing: {rel_path}"
            )
            continue
        src_text = src_path.read_text(encoding="utf-8", errors="replace")
        src_val = _parse_rust_constant_value(src_text, const_name)
        if src_val is None:
            errors.append(
                f"doc-code-fidelity: constant `{const_name}` not found or unparseable in `{rel_path}`"
            )
            continue
        if diagrams_text is not None:
            doc_val = _parse_diagram_constant_value(diagrams_text, const_name)
            if doc_val is None:
                errors.append(
                    f"doc-code-fidelity: docs/diagrams.md missing table row or unparseable value for `{const_name}`"
                )
            elif doc_val != src_val:
                errors.append(
                    f"doc-code-fidelity: docs/diagrams.md `{const_name}` value {doc_val} disagrees with `{rel_path}` value {src_val}"
                )

    # 3. Verify repo-relative links & backticked repo paths in audited tracked docs exist
    link_re = re.compile(r"\]\(([^)#\s]+)")
    path_re = re.compile(
        r"`((?:compiler|runtime|tools|web|dev|extras|docs|scripts|rules|tests|std|examples|proofs)/[A-Za-z0-9_./-]+)`"
    )
    for rel_doc in AUDITED_REFERENCE_DOCS:
        doc_path = root / rel_doc
        if not doc_path.exists():
            continue
        text = doc_path.read_text(encoding="utf-8", errors="replace")
        for m in link_re.finditer(text):
            target = m.group(1)
            if target.startswith(("http://", "https://", "mailto:", "#")):
                continue
            resolved = (doc_path.parent / target).resolve()
            if not resolved.exists():
                errors.append(
                    f"doc-code-fidelity: {rel_doc}: broken markdown link `{target}`"
                )
        for m in path_re.finditer(text):
            ref = m.group(1).rstrip(".,:;")
            if any(ch in ref for ch in ("*", "<", ">", "{", "}", "X.Y", "vX.")):
                continue
            clean_ref = re.sub(r":\d+(?:-\d+)?$", "", ref).split("::")[0]
            if not (root / clean_ref).exists():
                errors.append(
                    f"doc-code-fidelity: {rel_doc}: cited repo path does not exist: `{ref}`"
                )

    return errors


def _parse_rust_const_ints(text: str, prefix: str) -> dict[str, int]:
    """Extract integer constants matching `const PREFIX* : <ty> = <int>;`."""
    pat = re.compile(
        rf"\bconst\s+({re.escape(prefix)}[A-Z0-9_]*)\s*:\s*[a-zA-Z0-9_]+\s*=\s*(-?\d+)\s*;"
    )
    return {m.group(1): int(m.group(2)) for m in pat.finditer(text)}


def _parse_hew_const_ints(text: str, prefix: str) -> dict[str, int]:
    """Extract integer constants matching `const PREFIX*: <ty> = <int | 0 - int>;`."""
    pat = re.compile(
        rf"\bconst\s+({re.escape(prefix)}[A-Z0-9_]*)\s*:\s*[a-zA-Z0-9_]+\s*=\s*(?:(0\s*-\s*)?(-?\d+))\s*;"
    )
    result: dict[str, int] = {}
    for m in pat.finditer(text):
        value = int(m.group(3))
        if m.group(2):
            value = -value
        result[m.group(1)] = value
    return result


def _parse_rust_enum_variants(text: str, enum_name: str) -> list[tuple[str, int]]:
    """Extract `Variant = N,` entries from a `pub enum <enum_name> { ... }`."""
    m = re.search(
        rf"\bpub\s+enum\s+{re.escape(enum_name)}\s*\{{(.*?)\n\}}", text, flags=re.S
    )
    if not m:
        return []
    body = re.sub(r"//[^\n]*", "", m.group(1))
    return [
        (vm.group(1), int(vm.group(2)))
        for vm in re.finditer(r"\b([A-Z][A-Za-z0-9_]*)\s*=\s*(-?\d+)\s*,", body)
    ]


def _parse_hew_enum_variants(text: str, enum_name: str) -> list[str]:
    """Extract declaration-order variant names from a Hew `pub enum <enum_name> { ... }`."""
    m = re.search(
        rf"\bpub\s+enum\s+{re.escape(enum_name)}\s*\{{(.*?)\n\}}", text, flags=re.S
    )
    if not m:
        return []
    body = re.sub(r"//[^\n]*", "", m.group(1))
    return [vm.group(1) for vm in re.finditer(r"\b([A-Z][A-Za-z0-9_]*)\s*;", body)]


def check_cross_lang_abi_tables(root: Path) -> list[str]:
    """Verify manually mirrored Rust <-> Hew <-> C-header discriminant and constant tables."""
    errors: list[str] = []

    # 1. CrashKind: runtime/hew-runtime/src/internal/types.rs <-> std/failure.hew
    rt_types = root / "runtime/hew-runtime/src/internal/types.rs"
    std_fail = root / "std/failure.hew"
    if rt_types.exists() and std_fail.exists():
        rs_ck = _parse_rust_enum_variants(
            rt_types.read_text(encoding="utf-8"), "CrashKind"
        )
        hw_ck = _parse_hew_enum_variants(
            std_fail.read_text(encoding="utf-8"), "CrashKind"
        )
        if len(rs_ck) != len(hw_ck) or not rs_ck:
            errors.append(
                f"cross-lang-abi-tables: CrashKind count mismatch: Rust={len(rs_ck)} vs std/failure.hew={len(hw_ck)}"
            )
        else:
            for idx, ((rs_name, disc), hw_name) in enumerate(zip(rs_ck, hw_ck)):
                if disc != idx:
                    errors.append(
                        f"cross-lang-abi-tables: CrashKind::{rs_name} discriminant={disc}, expected {idx}"
                    )
                if idx > 0 and rs_name != hw_name:
                    errors.append(
                        f"cross-lang-abi-tables: CrashKind[{idx}] mismatch: Rust={rs_name} vs std/failure.hew={hw_name}"
                    )

    # 2. LinkPartition: std/link_monitor.hew <-> compiler/hew-sir/src/lower_call.rs.
    # SIR reads the written variant by declaration index: Crash 0, Unlink 1.
    std_lm = root / "std/link_monitor.hew"
    if std_lm.exists():
        hw_lp = _parse_hew_enum_variants(
            std_lm.read_text(encoding="utf-8"), "LinkPartition"
        )
        if hw_lp != ["Crash", "Unlink"]:
            errors.append(
                f"cross-lang-abi-tables: std/link_monitor.hew LinkPartition must declare [Crash, Unlink] in that order (hew-sir link_partition_kind), found {hw_lp}"
            )

    # 3. HostStatus: runtime/hew-cabi/src/host_error.rs <-> runtime/hew-cabi/include/hew_host.h
    rs_host = root / "runtime/hew-cabi/src/host_error.rs"
    h_host = root / "runtime/hew-cabi/include/hew_host.h"
    if rs_host.exists() and h_host.exists():
        rs_hs = _parse_rust_enum_variants(
            rs_host.read_text(encoding="utf-8"), "HostStatus"
        )
        h_text = h_host.read_text(encoding="utf-8")
        c_macros = {
            m.group(1): int(m.group(2))
            for m in re.finditer(
                r"^#define\s+(HEW_[A-Z0-9_]+)\s+INT32_C\((-?\d+)\)", h_text, re.M
            )
        }
        if not rs_hs:
            errors.append(
                "cross-lang-abi-tables: could not parse HostStatus variants from runtime/hew-cabi/src/host_error.rs"
            )
        for name, disc in rs_hs:
            macro = "HEW_" + re.sub(r"(?<!^)([A-Z])", r"_\1", name).upper()
            if c_macros.get(macro) != disc:
                errors.append(
                    f"cross-lang-abi-tables: HostStatus::{name}={disc} disagrees with hew_host.h `{macro}={c_macros.get(macro)}`"
                )

    # 4. WebSocket RECV_* & WS_* constants: runtime/hew-std/src/websocket.rs <-> std/net/websocket/websocket.hew
    rs_ws = root / "runtime/hew-std/src/websocket.rs"
    hw_ws = root / "std/net/websocket/websocket.hew"
    if rs_ws.exists() and hw_ws.exists():
        rs_text = rs_ws.read_text(encoding="utf-8")
        hw_text = hw_ws.read_text(encoding="utf-8")
        for prefix in ("RECV_", "WS_"):
            rs_map = _parse_rust_const_ints(rs_text, prefix)
            hw_map = _parse_hew_const_ints(hw_text, prefix)
            if not hw_map:
                errors.append(
                    f"cross-lang-abi-tables: std/net/websocket/websocket.hew declares no `{prefix}*` constants"
                )
            for name, val in hw_map.items():
                if rs_map.get(name) != val:
                    errors.append(
                        f"cross-lang-abi-tables: websocket.hew `{name}={val}` disagrees with runtime/hew-std/src/websocket.rs `{rs_map.get(name)}`"
                    )

    # 5. TLS_STATUS_* & TLS_CONNECT_* constants: runtime/hew-std/src/tls.rs <-> std/net/tls/tls.hew
    rs_tls = root / "runtime/hew-std/src/tls.rs"
    hw_tls = root / "std/net/tls/tls.hew"
    if rs_tls.exists() and hw_tls.exists():
        rs_text = rs_tls.read_text(encoding="utf-8")
        hw_text = hw_tls.read_text(encoding="utf-8")
        for prefix in ("TLS_STATUS_", "TLS_CONNECT_"):
            rs_map = _parse_rust_const_ints(rs_text, prefix)
            hw_map = _parse_hew_const_ints(hw_text, prefix)
            if not hw_map:
                errors.append(
                    f"cross-lang-abi-tables: std/net/tls/tls.hew declares no `{prefix}*` constants"
                )
            for name, val in hw_map.items():
                if rs_map.get(name) != val:
                    errors.append(
                        f"cross-lang-abi-tables: tls.hew `{name}={val}` disagrees with runtime/hew-std/src/tls.rs `{rs_map.get(name)}`"
                    )

    # 6. IO_ERROR_KIND_* tags: runtime/hew-runtime/src/stream_error.rs <-> std/fs.hew & std/net/net.hew
    rs_se = root / "runtime/hew-runtime/src/stream_error.rs"
    if rs_se.exists():
        rs_io = _parse_rust_const_ints(
            rs_se.read_text(encoding="utf-8"), "IO_ERROR_KIND_"
        )
        hw_fs = root / "std/fs.hew"
        if hw_fs.exists():
            fs_text = hw_fs.read_text(encoding="utf-8")
            fs_consts = _parse_hew_const_ints(fs_text, "IO_ERROR_KIND_")
            fs_mapping = {
                "IO_ERROR_KIND_NOT_FOUND": "IoError.NotFound",
                "IO_ERROR_KIND_PERMISSION_DENIED": "IoError.PermissionDenied",
                "IO_ERROR_KIND_ALREADY_EXISTS": "IoError.AlreadyExists",
                "IO_ERROR_KIND_TIMED_OUT": "IoError.TimedOut",
                "IO_ERROR_KIND_UNSUPPORTED": "IoError.Unsupported",
                "IO_ERROR_KIND_CANCELLED": "IoError.Cancelled",
            }
            for const_name, variant in fs_mapping.items():
                if const_name not in rs_io:
                    errors.append(
                        f"cross-lang-abi-tables: runtime/hew-runtime/src/stream_error.rs missing `{const_name}`"
                    )
                    continue
                expected_tag = rs_io[const_name]
                if fs_consts.get(const_name) != expected_tag:
                    errors.append(
                        f"cross-lang-abi-tables: std/fs.hew `{const_name}={fs_consts.get(const_name)}` disagrees with runtime/hew-runtime/src/stream_error.rs `{expected_tag}`"
                    )
                if not re.search(
                    rf"tag\s*==\s*{re.escape(const_name)}\s*\{{[^}}]*{re.escape(variant)}",
                    fs_text,
                    flags=re.S,
                ):
                    errors.append(
                        f"cross-lang-abi-tables: std/fs.hew does not map `{const_name}` to {variant}"
                    )

        hw_net = root / "std/net/net.hew"
        if hw_net.exists():
            net_text = hw_net.read_text(encoding="utf-8")
            net_consts = _parse_hew_const_ints(net_text, "IO_ERROR_KIND_")
            if not net_consts:
                errors.append(
                    "cross-lang-abi-tables: std/net/net.hew declares no `IO_ERROR_KIND_*` constants"
                )
            for name, val in net_consts.items():
                if rs_io.get(name) != val:
                    errors.append(
                        f"cross-lang-abi-tables: std/net/net.hew `{name}={val}` disagrees with runtime/hew-runtime/src/stream_error.rs `{rs_io.get(name)}`"
                    )
            net_mapping = {
                "IO_ERROR_KIND_CONNECTION_REFUSED": "NetError.ConnectionRefused",
                "IO_ERROR_KIND_ADDRESS_IN_USE": "NetError.AddressInUse",
                "IO_ERROR_KIND_TIMED_OUT": "NetError.TimedOut",
                "IO_ERROR_KIND_CANCELLED": "NetError.Cancelled",
                "IO_ERROR_KIND_ADDRESS_NOT_AVAILABLE": "NetError.AddressNotAvailable",
            }
            for const_name, variant in net_mapping.items():
                if const_name not in net_consts:
                    errors.append(
                        f"cross-lang-abi-tables: std/net/net.hew missing `{const_name}` constant"
                    )
                elif not re.search(
                    rf"tag\s*==\s*{re.escape(const_name)}\s*\{{[^}}]*{re.escape(variant)}",
                    net_text,
                    flags=re.S,
                ):
                    errors.append(
                        f"cross-lang-abi-tables: std/net/net.hew does not map `{const_name}` to {variant}"
                    )

    # 7. QUIC status constants: runtime/hew-std/src/quic.rs <-> std/net/quic/quic.hew
    rs_quic = root / "runtime/hew-std/src/quic.rs"
    hw_quic = root / "std/net/quic/quic.hew"
    if rs_quic.exists() and hw_quic.exists():
        rs_map = _parse_rust_const_ints(
            rs_quic.read_text(encoding="utf-8"), "HEW_QUIC_ERR_"
        )
        hw_map = _parse_hew_const_ints(hw_quic.read_text(encoding="utf-8"), "QUIC_")
        quic_pairs = (
            ("QUIC_ABSENT_HANDLE", "HEW_QUIC_ERR_ABSENT_HANDLE"),
            ("QUIC_CANCELLED", "HEW_QUIC_ERR_CANCELLED"),
        )
        for hw_name, rs_name in quic_pairs:
            if hw_name not in hw_map or rs_name not in rs_map:
                errors.append(
                    f"cross-lang-abi-tables: missing QUIC status constant `{hw_name}` ({hw_map.get(hw_name)}) / `{rs_name}` ({rs_map.get(rs_name)})"
                )
            elif hw_map[hw_name] != rs_map[rs_name]:
                errors.append(
                    f"cross-lang-abi-tables: quic.hew `{hw_name}={hw_map[hw_name]}` disagrees with runtime/hew-std/src/quic.rs `{rs_name}={rs_map[rs_name]}`"
                )

    return errors


def check_fixed_hash_order(root: Path) -> list[str]:
    """Keep randomly seeded maps out of the compiler.

    Output may then depend on the source alone, never on the order in which one
    run happened to visit a map.
    """
    seeded = re.compile(r"\b(?:std::)?collections::(?:\{[^;]*?\b)?Hash(?:Map|Set)\b")
    errors: list[str] = []
    for crate in FIXED_HASH_CRATES:
        source = crate_directory(root, crate) / "src"
        for path in sorted(source.rglob("*.rs")):
            text = path.read_text(encoding="utf-8")
            for match in seeded.finditer(text):
                line = text.count("\n", 0, match.start()) + 1
                errors.append(
                    f"fixed-hash-order: {path.relative_to(root).as_posix()}:{line}: "
                    "use rustc_hash::FxHashMap or FxHashSet"
                )
    return errors


# Calls that open a socket, start a process, look up a host name or load code.
_HOST_ACCESS = re.compile(
    r"\b(?:"
    r"Command::new"
    r"|(?:Tcp|Unix)Listener::bind\w*"
    r"|(?:Udp|Tcp)Socket::(?:bind|new)\w*|UnixDatagram::\w+"
    r"|(?:Tcp|Unix)Stream::connect\w*"
    r"|Socket::new\w*"
    r"|Endpoint::(?:client|server|new\w*)"
    r"|Client::(?:builder|new)|SmtpTransport::\w+"
    r"|to_socket_addrs|lookup_host|getaddrinfo"
    r"|libc::(?:socket|connect|fork|vfork|exec\w*|posix_spawn\w*|system|popen|dlopen)"
    r"|CreateProcess\w*|WSASocket\w*|LoadLibrary\w*"
    r")\b(?=\s*[(),])"
)

# Capabilities whose values only exist once `generator::host` or the file
# policy (`checked_path`) has let one be opened.
_OPENED_THROUGH_HOST = frozenset(
    {
        "filesystem-streams",
        "directory-resources",
        "filesystem-inspection",
        "http-client",
        "smtp",
        "websocket",
        "http-server",
        "tcp-networking",
        "process-execution",
        "tls",
        "quic",
        "dns",
        "distributed",
    }
)


# Rust text that may hold quotes, braces or slashes of its own.
_RUST_TEXT = re.compile(
    r"""//[^\n]*|/\*.*?\*/|\br(?P<hashes>\#*)".*?"(?P=hashes)"""
    r"""|"(?:\\.|[^"\\])*"|'(?:\\[^\n']+|\\'|[^'\\\n])'""",
    re.S,
)
_TEST_ITEM = r"#\[cfg\(\s*(?:all\(\s*)?test\b[^\]]*\]\s*(?:#\[[^\]]*\]\s*)*(?:pub(?:\([^)]*\))?\s+)?"


def _rust_code(path: Path) -> str:
    """Code of `path`, its comments dropped and its literals emptied."""
    return _RUST_TEXT.sub(
        lambda text: " " if text.group().startswith("/") else '""',
        path.read_text(encoding="utf-8"),
    )


def _without_test_items(code: str) -> str:
    """`code` without the modules and functions under `#[cfg(test)]`."""
    item = re.compile(
        _TEST_ITEM + r"(?:mod\s+\w+\s*\{|(?:\w+\s+|\"\"\s+)*fn\s[^{;]*\{)"
    )
    while match := item.search(code):
        end = _balanced_brace_end(code, match.end() - 1)
        code = code[: match.start()] + code[end + 1 :]
    return code


def _test_module_files(src: Path) -> set[Path]:
    """Files and directories that `#[cfg(test)] mod name;` declares."""
    declared = re.compile(_TEST_ITEM + r"mod\s+(\w+)\s*;")
    found: set[Path] = set()
    for path in src.rglob("*.rs"):
        root = path.name in ("lib.rs", "mod.rs")
        base = path.parent if root else path.with_suffix("")
        for name in declared.findall(_rust_code(path)):
            found |= {base / f"{name}.rs", base / name}
    return found


def _inside_generator_host(code: str, position: int) -> bool:
    """Whether `position` is within the arguments of `generator::host(...)`."""
    depth = 0
    for index in range(position - 1, -1, -1):
        if code[index] == ")":
            depth += 1
        elif code[index] == "(":
            if depth:
                depth -= 1
            elif code[:index].endswith(
                ("generator::host", "generator::host_for_runtime")
            ):
                return True
    return False


def check_generator_host_access(root: Path) -> list[str]:
    """Keep the host out of build-time generators.

    A generator's output may depend only on its declared inputs. The runtime
    refuses everything else in `runtime/hew-runtime/src/generator.rs`, so each way out
    of the process has to pass through it.
    """
    errors: list[str] = []
    bodies: dict[str, str] = {}
    exported = re.compile(r'\bextern\s+""\s+fn\s+(\w+)')
    for crate in ("hew-runtime", "hew-std"):
        src = crate_directory(root, crate) / "src"
        tests = _test_module_files(src)
        for path in sorted(src.rglob("*.rs")):
            if tests & {path, *path.parents}:
                continue
            code = _without_test_items(_rust_code(path))
            for match in _HOST_ACCESS.finditer(code):
                if not _inside_generator_host(code, match.start()):
                    errors.append(
                        f"generator-host-access: {path.relative_to(root).as_posix()}: "
                        f"`{match.group()}` must run inside `generator::host(...)`"
                    )
            for match in exported.finditer(code):
                brace = code.find("{", match.end())
                body = code[brace : _balanced_brace_end(code, brace) + 1]
                bodies[match.group(1)] = bodies.get(match.group(1), "") + body

    manifest = root / "wasm-capability-manifest.toml"
    if not manifest.exists():
        return errors
    for feature in tomllib.loads(manifest.read_text(encoding="utf-8"))["feature"]:
        if feature["id"] in _OPENED_THROUGH_HOST:
            continue
        refusals = [
            (endpoint, "generators", "generator::refuse")
            for endpoint in feature.get("generate_endpoints", [])
        ] + [
            (endpoint, "deterministic runs", "driver::refuse_host")
            for endpoint in feature.get("deterministic_endpoints", [])
        ]
        for endpoint, run, refusal in refusals:
            # An awaited operation is exported under its `hew_async_` name.
            waiting = endpoint.replace("hew_", "hew_async_", 1)
            body = bodies.get(endpoint) or bodies.get(waiting, "")
            if f"{refusal}(" not in body:
                errors.append(
                    f"generator-host-access: `{endpoint}` is refused to {run} by "
                    f"{manifest.name} ({feature['id']}) and must call `{refusal}`"
                )
    return errors


CHECKS = {
    "crate-dag": check_crate_dag,
    "workspace-versions": check_workspace_versions,
    "system-lane-provenance": check_system_lane_provenance,
    "stdlib-contract": check_stdlib_contract,
    "shortcut-comments": check_shortcut_comments,
    "doc-code-fidelity": check_doc_code_fidelity,
    "cross-lang-abi-tables": check_cross_lang_abi_tables,
    "fixed-hash-order": check_fixed_hash_order,
    "generator-host-access": check_generator_host_access,
}

FIXED_HASH_CRATES = (
    "hew-lexer",
    "hew-parser",
    "hew-expand",
    "hew-types",
    "hew-hir",
    "hew-sir",
    "hew-mir",
    "hew-codegen",
    "hew-codegen-wasm",
    "hew-wasm-ir",
    "hew-compile",
)


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--root",
        type=Path,
        default=ROOT,
        help="Repository root to inspect (defaults to workspace root).",
    )
    parser.add_argument(
        "--only",
        action="append",
        choices=sorted(CHECKS),
        help="Run only the named check(s).",
    )
    args = parser.parse_args(argv)

    selected = args.only or list(CHECKS)
    all_errors: list[str] = []
    for name in selected:
        all_errors.extend(CHECKS[name](args.root.resolve()))

    if all_errors:
        for err in all_errors:
            print(f"ERROR: {err}", file=sys.stderr)
        print(
            f"architecture-contracts: FAILED ({len(all_errors)} violation(s) across {len(selected)} check(s))",
            file=sys.stderr,
        )
        return 1

    print(f"architecture-contracts: PASS ({', '.join(selected)})")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
