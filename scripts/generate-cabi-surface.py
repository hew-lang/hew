#!/usr/bin/env python3
"""Generate and verify the C ABI surface manifest, header, and codegen tables.

Every live `#[no_mangle]` runtime/stdlib export must appear in
`scripts/runtime-export-classification.toml` (or its generated declaration
projection) with no dead or non-exported entries. Measured ownership contracts
from `[[ownership.contracts]]` are projected directly into `cabi-surface.json`
and `hew_cabi_surface.h`; rows without a contract remain `"unmeasured"`.
"""

from __future__ import annotations

import argparse
import functools
import json
import re
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Any

sys.path.insert(0, str(Path(__file__).resolve().parent / "lib"))
from runtime_classification import load_document  # noqa: E402
from codegen_cabi import codegen_abi_text  # noqa: E402

ROOT = Path(__file__).resolve().parent.parent
MANIFEST = ROOT / "scripts" / "cabi-surface.json"
HEADER = ROOT / "runtime/hew-cabi" / "include" / "hew_cabi_surface.h"
C_RECORDS = ROOT / "compiler/hew-mir" / "src" / "generated_c_records.rs"
CODEGEN_ABI = ROOT / "compiler/hew-codegen" / "src" / "physical" / "generated_c_abi.rs"
RUNTIME_EXPORT_CLASSIFICATION = ROOT / "scripts" / "runtime-export-classification.toml"
GENERATED_RUNTIME_DECLARATIONS = (
    ROOT / "scripts" / "generated-runtime-declarations.toml"
)
CLASSIFICATION_TIERS = (
    "stable",
    "stable-stdlib",
    "non-declarable",
    "non-declarable-stdlib",
    "public-host",
    "public-host-stdlib",
)
TARGETS = ("native", "wasm32-wasip1")
SOURCE_ENCODING = "utf-8"
NO_MANGLE_ATTRIBUTES = {"no_mangle", "unsafe(no_mangle)"}


def parse_args(argv: list[str] | None) -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument(
        "--write", action="store_true", help="regenerate checked-in outputs"
    )
    mode.add_argument(
        "--check", action="store_true", help="verify source and generated outputs"
    )
    mode.add_argument(
        "--validate", action="store_true", help="verify one manifest against source"
    )
    parser.add_argument("--manifest", type=Path, default=MANIFEST)
    parser.add_argument("--header", type=Path, default=HEADER)
    return parser.parse_args(argv)


def line_at(text: str, offset: int) -> int:
    return text.count("\n", 0, offset) + 1


def balanced_end(text: str, open_offset: int, opener: str, closer: str) -> int:
    depth = 0
    for index in range(open_offset, len(text)):
        if text[index] == opener:
            depth += 1
        elif text[index] == closer:
            depth -= 1
            if depth == 0:
                return index
    raise ValueError("unbalanced source declaration")


def split_arguments(value: str) -> list[str]:
    arguments: list[str] = []
    depth = 0
    start = 0
    for index, char in enumerate(value):
        if char in "(<[":
            depth += 1
        elif char in ")]" or (char == ">" and (index == 0 or value[index - 1] != "-")):
            depth -= 1
        elif char == "," and depth == 0:
            arguments.append(value[start:index].strip())
            start = index + 1
    if value[start:].strip():
        arguments.append(value[start:].strip())
    return arguments


def normalized_signature(text: str, fn_offset: int) -> tuple[str, str]:
    open_paren = text.find("(", fn_offset)
    close_paren = balanced_end(text, open_paren, "(", ")")
    body_end = text.find("{", close_paren)
    semi_end = text.find(";", close_paren)
    end = min(point for point in (body_end, semi_end) if point != -1)
    signature = re.sub(r"\s+", " ", text[fn_offset:end]).strip()
    raw_signature = signature
    signature = re.sub(r"([,(])\s*(?:mut\s+)?[A-Za-z_]\w*\s*:\s*", r"\1 ", signature)
    signature = re.sub(r"(?:crate|super)(?:::\w+)*::", "", signature)
    signature = signature.replace("std::ffi::", "")
    return signature, raw_signature


def cfg_arguments(expression: str) -> list[str]:
    open_paren = expression.find("(")
    if open_paren == -1:
        return []
    close_paren = balanced_end(expression, open_paren, "(", ")")
    return split_arguments(expression[open_paren + 1 : close_paren])


def evaluate_cfg(expression: str, wasm: bool) -> bool:
    expression = expression.strip()
    if expression.startswith("cfg(") and expression.endswith(")"):
        expression = expression[4:-1].strip()
    if expression.startswith("not(") and expression.endswith(")"):
        return not evaluate_cfg(cfg_arguments(expression)[0], wasm)
    if expression.startswith("all(") and expression.endswith(")"):
        return all(
            evaluate_cfg(argument, wasm) for argument in cfg_arguments(expression)
        )
    if expression.startswith("any(") and expression.endswith(")"):
        return any(
            evaluate_cfg(argument, wasm) for argument in cfg_arguments(expression)
        )
    # `hew_protocol_host` is set only when the Loom proofs crate includes
    # runtime sources; like `test`, it never selects the shipped surface.
    if expression in {"test", "hew_protocol_host"}:
        return False
    if expression in {"unix", 'target_os = "macos"'}:
        return not wasm
    if expression == "windows":
        return False
    if expression in {
        'target_os = "wasi"',
        'target_arch = "wasm32"',
        'target_family = "wasm"',
    }:
        return wasm
    if expression.startswith("target_"):
        return not wasm
    # Feature and compiler-version cfgs are not target selectors. Their
    # declaration remains part of the default exported surface for this census.
    return True


def local_cfg_expressions(text: str, declaration_offset: int) -> list[str]:
    expressions: list[str] = []
    lines = text[:declaration_offset].splitlines()
    for line in reversed(lines):
        stripped = line.strip()
        if not stripped or stripped.startswith("//") or stripped.startswith("///"):
            continue
        match = re.fullmatch(r"#\[cfg\((.*)\)\]", stripped)
        if match is not None:
            expressions.append(match.group(1))
            continue
        if stripped.startswith("#["):
            continue
        break
    return expressions


_ENCLOSING_MOD_PATTERN = re.compile(
    r"(?P<attrs>(?:\s*#\[[^\]]+\])+)"
    r"\s*(?:pub(?:\([^)]*\))?\s+)?mod\s+\w+\s*\{",
    re.DOTALL,
)
_MOD_DECL_PATTERN = re.compile(
    r"(?P<attrs>(?:\s*#\[[^\]]+\])*)"
    r"\s*(?:pub(?:\([^)]*\))?\s+)?mod\s+" + r"(?P<name>\w+)\s*(?:;|\{)",
    re.DOTALL,
)
_CFG_ATTR_PATTERN = re.compile(r"#\[cfg\((.*)\)\]")
_PATH_ATTR_PATTERN = re.compile(r'#\[path\s*=\s*"([^"]+)"\]')


@functools.lru_cache(maxsize=None)
def _enclosing_cfg_blocks(text: str) -> tuple[tuple[int, int, tuple[str, ...]], ...]:
    blocks: list[tuple[int, int, tuple[str, ...]]] = []
    for match in _ENCLOSING_MOD_PATTERN.finditer(text):
        block_expressions = tuple(_CFG_ATTR_PATTERN.findall(match.group("attrs")))
        if not any(
            all(evaluate_cfg(expression, wasm) for expression in block_expressions)
            for wasm in (False, True)
        ):
            continue
        block_open = match.end() - 1
        block_end = balanced_end(text, block_open, "{", "}")
        blocks.append((block_open, block_end, block_expressions))
    return tuple(blocks)


def enclosing_cfg_expressions(text: str, declaration_offset: int) -> list[str]:
    expressions: list[str] = []
    for block_open, block_end, block_expressions in _enclosing_cfg_blocks(text):
        if block_open < declaration_offset < block_end:
            expressions.extend(block_expressions)
    return expressions


@functools.lru_cache(maxsize=None)
def _mod_declarations(
    parent: Path,
) -> tuple[tuple[str, str | None, tuple[str, ...]], ...]:
    source = parent.read_text(encoding=SOURCE_ENCODING)
    declarations: list[tuple[str, str | None, tuple[str, ...]]] = []
    for match in _MOD_DECL_PATTERN.finditer(source):
        attrs = match.group("attrs")
        path_match = _PATH_ATTR_PATTERN.search(attrs)
        explicit_path = path_match.group(1) if path_match is not None else None
        cfgs = tuple(_CFG_ATTR_PATTERN.findall(attrs))
        declarations.append((match.group("name"), explicit_path, cfgs))
    return tuple(declarations)


@functools.lru_cache(maxsize=None)
def module_cfg_expressions(path: Path) -> tuple[str, ...]:
    for root_name in ("runtime/hew-runtime", "runtime/hew-std"):
        source_root = ROOT / root_name / "src"
        try:
            relative = path.relative_to(source_root)
        except ValueError:
            continue
        parts = list(relative.with_suffix("").parts)
        if parts == ["lib"]:
            return ()
        parent = source_root / "lib.rs"
        expressions: list[str] = []
        for part in parts:
            declarations = _mod_declarations(parent)
            match = next(
                (
                    candidate
                    for candidate in declarations
                    if candidate[0] == part
                    or Path(
                        candidate[1] if candidate[1] is not None else candidate[0]
                    ).stem
                    == part
                ),
                None,
            )
            if match is None:
                break
            module_name, explicit_path, cfgs = match
            expressions.extend(cfgs)
            file_candidate = (
                parent.parent / explicit_path
                if explicit_path is not None
                else parent.parent / f"{module_name}.rs"
            )
            mod_candidate = parent.parent / module_name / "mod.rs"
            if file_candidate.exists():
                parent = file_candidate
            elif mod_candidate.exists():
                parent = mod_candidate
            else:
                break
        return tuple(expressions)
    return ()


def declaration_targets(path: Path, text: str, declaration_offset: int) -> list[str]:
    expressions = (
        local_cfg_expressions(text, declaration_offset)
        + enclosing_cfg_expressions(text, declaration_offset)
        + list(module_cfg_expressions(path))
    )
    return [
        target
        for target, wasm in (("native", False), ("wasm32-wasip1", True))
        if all(evaluate_cfg(expression, wasm) for expression in expressions)
    ]


@functools.lru_cache(maxsize=1)
def source_files() -> tuple[tuple[Path, str], ...]:
    files: list[tuple[Path, str]] = []
    for source_root in (ROOT / "runtime/hew-runtime" / "src", ROOT / "runtime/hew-std" / "src"):
        for path in sorted(source_root.rglob("*.rs")):
            files.append((path, path.read_text(encoding=SOURCE_ENCODING)))
    return tuple(files)


def macro_signatures(
    sources: list[tuple[Path, str]] | tuple[tuple[Path, str], ...],
) -> list[tuple[Path, str, int, str, str, bool]]:
    recovered: list[tuple[Path, str, int, str, str, bool]] = []
    for path, source in sources:
        templates: dict[str, tuple[str, bool] | None] = {}
        for macro_match in re.finditer(r"\bmacro_rules!\s+(\w+)\s*\{", source):
            macro_end = balanced_end(source, macro_match.end() - 1, "{", "}")
            macro_text = source[macro_match.start() : macro_end]
            fn_match = re.search(r"\bfn\s+\$name\b", macro_text)
            if "no_mangle" not in macro_text:
                continue
            if fn_match is None:
                templates[macro_match.group(1)] = None
            else:
                template, _ = normalized_signature(macro_text, fn_match.start())
                templates[macro_match.group(1)] = (
                    template,
                    'extern "C-unwind"' in macro_text[: fn_match.start()],
                )
        for macro_name, template in templates.items():
            invocation = re.compile(re.escape(macro_name) + r"!\s*(?P<opener>[\(\{])")
            for match in invocation.finditer(source):
                opener = match.group("opener")
                closer = ")" if opener == "(" else "}"
                invocation_end = balanced_end(source, match.end() - 1, opener, closer)
                arguments = source[match.end() : invocation_end]
                if template is None or opener == "{":
                    fn_match = re.search(r"\bfn\s+(hew_\w+)", arguments)
                    if fn_match is None:
                        continue
                    fn_offset = match.end() + fn_match.start()
                    signature, _ = normalized_signature(source, fn_offset)
                    recovered.append(
                        (
                            path,
                            source,
                            match.start(),
                            fn_match.group(1),
                            signature,
                            'extern "C-unwind"' in arguments[: fn_match.start()],
                        )
                    )
                    continue
                concrete = re.search(
                    r"(?:#\[[^\]]+\]\s*)*\b(hew_\w+)\s*,\s*([^,\n)]+)",
                    arguments,
                    re.DOTALL,
                )
                if concrete is None:
                    continue
                symbol, concrete_type = concrete.groups()
                signature, unwind = template
                recovered.append(
                    (
                        path,
                        source,
                        match.start(),
                        symbol,
                        signature.replace("$name", symbol).replace(
                            "$ty", concrete_type.strip()
                        ),
                        unwind,
                    )
                )
    return recovered


def nul_and_extent(raw_signature: str) -> tuple[str, str]:
    has_pointer = any(marker in raw_signature for marker in ("*const", "*mut", "&mut"))
    has_length = re.search(r"\b(len|size|count|capacity|argc|out_len)\b", raw_signature)
    nul = "nul-terminated" if "c_char" in raw_signature else "not-applicable"
    if not has_pointer:
        extent = "not-applicable"
    elif has_length:
        extent = "length-or-count"
    else:
        extent = "no-in-signature-extent"
    return nul, extent


def classification_and_ownership() -> tuple[dict[str, str], dict[str, dict[str, Any]]]:
    document = load_document(
        RUNTIME_EXPORT_CLASSIFICATION, GENERATED_RUNTIME_DECLARATIONS
    )
    result: dict[str, str] = {}
    for tier in CLASSIFICATION_TIERS:
        symbols = document.get(tier, [])
        if not isinstance(symbols, list) or any(
            not isinstance(symbol, str) for symbol in symbols
        ):
            raise ValueError(
                f"{RUNTIME_EXPORT_CLASSIFICATION}: {tier} must be a list of symbols"
            )
        for symbol in symbols:
            if symbol in result:
                raise ValueError(
                    f"{RUNTIME_EXPORT_CLASSIFICATION}: {symbol} is in both {result[symbol]} and {tier}"
                )
            result[symbol] = tier
    ownership: dict[str, dict[str, Any]] = {}
    contracts = document.get("ownership", {}).get("contracts", [])
    if not isinstance(contracts, list):
        raise ValueError(
            f"{RUNTIME_EXPORT_CLASSIFICATION}: ownership.contracts must be a list"
        )
    for contract in contracts:
        if not isinstance(contract, dict) or not isinstance(
            contract.get("symbol"), str
        ):
            raise ValueError(
                f"{RUNTIME_EXPORT_CLASSIFICATION}: ownership contract missing symbol"
            )
        symbol = contract["symbol"]
        if symbol in ownership:
            raise ValueError(
                f"{RUNTIME_EXPORT_CLASSIFICATION}: duplicate ownership contract for {symbol}"
            )
        projected: dict[str, Any] = {
            "result": contract["result"],
            "params": list(contract["params"]),
            "release_symbol": contract["release-symbol"],
            "discharge_depth": contract["discharge-depth"],
        }
        if contract.get("result-retention"):
            projected["result_retention"] = contract["result-retention"]
        if contract.get("resource-result-type"):
            projected["resource_result_type"] = contract["resource-result-type"]
        if contract.get("resource-param-types"):
            projected["resource_param_types"] = list(contract["resource-param-types"])
        ownership[symbol] = projected
    return result, ownership


def classification() -> dict[str, str]:
    return classification_and_ownership()[0]


@functools.lru_cache(maxsize=1)
def function_source() -> dict[str, dict[str, dict[str, Any]]]:
    functions = {target: {} for target in TARGETS}
    sources = source_files()
    outer_attr = r'#\[(?:[^\[\]"]|"(?:\\.|[^"\\])*"|\[[^\[\]]*\])*\]'
    comment = r"(?>//[^\n]*|/\*.*?\*/)"
    direct_pattern = re.compile(
        rf"(?P<attrs>(?:{outer_attr}(?:\s|{comment})*)+)"
        r'(?:pub\s+)?(?:const\s+)?(?:unsafe\s+)?extern\s+"(?P<abi>C(?:-unwind)?)"\s+'
        r"(?P<fn>fn)\s+(?P<symbol>hew_\w+)",
        re.DOTALL,
    )
    attribute_pattern = re.compile(rf"{comment}|(?P<attr>{outer_attr})", re.DOTALL)
    candidates: list[tuple[Path, str, int, str, str, str, list[str], bool, bool]] = []
    for path, source in sources:
        for match in direct_pattern.finditer(source):
            cfgs = []
            exports = []
            cold = False
            for attr in attribute_pattern.finditer(match.group("attrs")):
                if attr.group("attr") is None:
                    continue
                body = attr.group()[2:-1].strip()
                cold |= body == "cold"
                if body.startswith("cfg("):
                    cfgs.append(body)
                if body in NO_MANGLE_ATTRIBUTES:
                    exports.append((attr.start(), None))
                elif body.startswith("cfg_attr("):
                    predicate, *attributes = cfg_arguments(body)
                    if NO_MANGLE_ATTRIBUTES.intersection(attributes):
                        exports.append((attr.start(), predicate))
            if not exports:
                continue
            targets = [
                target
                for target in declaration_targets(path, source, match.start())
                if all(evaluate_cfg(cfg, target == "wasm32-wasip1") for cfg in cfgs)
                and any(
                    predicate is None
                    or evaluate_cfg(predicate, target == "wasm32-wasip1")
                    for _, predicate in exports
                )
            ]
            signature, raw_signature = normalized_signature(source, match.start("fn"))
            candidates.append(
                (
                    path,
                    source,
                    match.start("attrs") + exports[0][0],
                    match.group("symbol"),
                    signature,
                    raw_signature,
                    targets,
                    match.group("abi") == "C-unwind",
                    cold,
                )
            )
    for path, source, offset, symbol, signature, unwind in macro_signatures(sources):
        candidates.append(
            (
                path,
                source,
                offset,
                symbol,
                signature,
                signature,
                declaration_targets(path, source, offset),
                unwind,
                False,
            )
        )

    for (
        path,
        source,
        offset,
        symbol,
        signature,
        raw_signature,
        targets,
        unwind,
        cold,
    ) in candidates:
        source_location = f"{path.relative_to(ROOT)}:{line_at(source, offset)}"
        nul, extent = nul_and_extent(raw_signature)
        for target in targets:
            row = {
                "signature": signature,
                "source": source_location,
                "nul": nul,
                "extent": extent,
                "unwind": unwind,
                "cold": cold,
            }
            existing = functions[target].get(symbol)
            if existing is not None and any(
                existing[field] != row[field]
                for field in ("signature", "nul", "extent", "unwind", "cold")
            ):
                raise ValueError(
                    f"{symbol} has conflicting {target} source declarations: "
                    f"{existing['source']} and {source_location}"
                )
            if existing is None:
                functions[target][symbol] = row
    return functions


def static_source() -> dict[str, dict[str, dict[str, str]]]:
    statics = {target: {} for target in TARGETS}
    sources = source_files()
    map_path = ROOT / "runtime/hew-cabi" / "src" / "map.rs"
    map_text = map_path.read_text(encoding=SOURCE_ENCODING)
    declared_layouts = {
        match.group(1): match.group(2)
        for match in re.finditer(
            r"pub\s+static\s+(hew_layout_[A-Za-z0-9_]+)\s*:\s*([A-Za-z0-9_:]+);",
            map_text,
        )
    }
    definitions: dict[str, tuple[str, str]] = {}
    static_pattern = re.compile(
        r"#\[(?:unsafe\()?no_mangle\)?\]"
        r"(?:\s*#\[[^\]]+\])*"
        r"\s*pub\s+static\s+([A-Za-z_][A-Za-z0-9_]*)\s*:\s*([^=;]+)",
        re.DOTALL,
    )
    for path, source in sources:
        for match in static_pattern.finditer(source):
            symbol, type_name = match.groups()
            if not symbol.startswith(("hew_", "HEW_")):
                continue
            collapsed_type = re.sub(r"\\s+", " ", type_name).strip()
            signature = f"static {symbol}: {collapsed_type}"
            definitions[symbol] = (
                signature,
                f"{path.relative_to(ROOT)}:{line_at(source, match.start())}",
            )
            for target in declaration_targets(path, source, match.start()):
                statics[target][symbol] = {
                    "signature": signature,
                    "source": definitions[symbol][1],
                    "nul": "not-applicable",
                    "extent": "not-applicable",
                }
    for path, source in sources:
        templates: dict[str, str] = {}
        for macro_match in re.finditer(r"\bmacro_rules!\s+(\w+)\s*\{", source):
            macro_end = balanced_end(source, macro_match.end() - 1, "{", "}")
            macro_text = source[macro_match.start() : macro_end]
            static_match = re.search(
                r"#\[no_mangle\]\s*pub\s+static\s+\$name\s*:\s*([A-Za-z0-9_:]+)",
                macro_text,
            )
            if static_match is not None:
                templates[macro_match.group(1)] = static_match.group(1)
        for macro_name, type_name in templates.items():
            invocation = re.compile(re.escape(macro_name) + r"!\s*\(")
            for match in invocation.finditer(source):
                invocation_end = balanced_end(source, match.end() - 1, "(", ")")
                symbol_match = re.search(
                    r"\b(hew_\w+)\b", source[match.end() : invocation_end]
                )
                if symbol_match is None:
                    continue
                symbol = symbol_match.group(1)
                signature = f"static {symbol}: {type_name}"
                source_location = (
                    f"{path.relative_to(ROOT)}:{line_at(source, match.start())}"
                )
                definitions[symbol] = (signature, source_location)
                for target in declaration_targets(path, source, match.start()):
                    statics[target][symbol] = {
                        "signature": signature,
                        "source": source_location,
                        "nul": "not-applicable",
                        "extent": "not-applicable",
                    }
    missing = sorted(set(declared_layouts) - set(definitions))
    extra = sorted(
        symbol
        for symbol in definitions
        if symbol.startswith("hew_layout_") and symbol not in declared_layouts
    )
    if missing or extra:
        raise ValueError(
            f"layout static declarations differ: source-only={missing}, declaration-only={extra}"
        )
    return statics


def expected_manifest() -> dict[str, Any]:
    classes, ownership_contracts = classification_and_ownership()
    functions = function_source()
    statics = static_source()

    live_functions = set().union(*(set(rows) for rows in functions.values()))
    unclassified = sorted(live_functions - set(classes))
    if unclassified:
        raise ValueError(
            f"unclassified live exports missing from {RUNTIME_EXPORT_CLASSIFICATION}: "
            + ", ".join(unclassified)
        )
    dead_classified = sorted(set(classes) - live_functions)
    if dead_classified:
        raise ValueError(
            f"dead or non-exported symbols classified in {RUNTIME_EXPORT_CLASSIFICATION}: "
            + ", ".join(dead_classified)
        )

    def rows_for(
        source: dict[str, dict[str, dict[str, str]]],
        static: bool,
    ) -> list[dict[str, Any]]:
        rows: list[dict[str, Any]] = []
        for symbol in sorted(set().union(*(set(rows) for rows in source.values()))):
            availability = [target for target in TARGETS if symbol in source[target]]
            record = source[availability[0]][symbol]
            rows.append(
                {
                    "symbol": symbol,
                    "signature": {
                        target: source[target][symbol]["signature"]
                        for target in availability
                    },
                    "availability": availability,
                    "nul": record["nul"],
                    "extent": record["extent"],
                    "classification": (
                        "layout-descriptor"
                        if static and symbol.startswith("hew_layout_")
                        else "runtime-static"
                        if static
                        else classes[symbol]
                    ),
                    "ownership": (
                        "unmeasured"
                        if static
                        else ownership_contracts.get(symbol, "unmeasured")
                    ),
                }
            )
        return rows

    return {
        "version": 1,
        "functions": rows_for(functions, static=False),
        "statics": rows_for(statics, static=True),
    }


def canonical_json(document: dict[str, Any]) -> str:
    return json.dumps(document, indent=2, sort_keys=True) + "\n"


def c_string(value: str) -> str:
    return json.dumps(value)


def clang_format(source: str) -> str:
    try:
        result = subprocess.run(
            ["clang-format"],
            check=False,
            input=source,
            capture_output=True,
            text=True,
        )
    except OSError as error:
        raise RuntimeError(f"cannot run clang-format: {error}") from error
    if result.returncode:
        raise RuntimeError(f"clang-format failed: {result.stderr.strip()}")
    return result.stdout


OWNERSHIP_ENUM = {
    "none": "HEW_CABI_OWNERSHIP_NONE",
    "borrowed": "HEW_CABI_OWNERSHIP_BORROWED",
    "fresh": "HEW_CABI_OWNERSHIP_FRESH",
    "owned": "HEW_CABI_OWNERSHIP_OWNED",
    "retained": "HEW_CABI_OWNERSHIP_RETAINED",
}


def header_text(document: dict[str, Any]) -> str:
    def ownership_fields(row: dict[str, Any]) -> tuple[str, str]:
        ownership = row["ownership"]
        if ownership == "unmeasured":
            return "HEW_CABI_OWNERSHIP_UNMEASURED", "NULL"
        enum_name = OWNERSHIP_ENUM[ownership["result"]]
        release = ownership.get("release_symbol", "")
        return enum_name, (c_string(release) if release else "NULL")

    def array(name: str, rows: list[dict[str, Any]]) -> str:
        entries = "".join(
            "    {"
            + ", ".join(
                c_string(value)
                for value in (
                    row["symbol"],
                    json.dumps(row["signature"], sort_keys=True),
                    ",".join(row["availability"]),
                    row["classification"],
                    row["nul"],
                    row["extent"],
                )
            )
            + f", {ownership_fields(row)[0]}, {ownership_fields(row)[1]}}},\n"
            for row in rows
        )
        return (
            f"static const struct hew_cabi_manifest_row {name}[] = {{\n"
            + entries
            + "};\n"
        )

    unformatted = (
        "/* Generated by scripts/generate-cabi-surface.py; do not edit manually. */\n"
        "#ifndef HEW_CABI_SURFACE_H\n#define HEW_CABI_SURFACE_H\n\n"
        "#include <stddef.h>\n\n"
        "enum hew_cabi_manifest_ownership {\n"
        "    HEW_CABI_OWNERSHIP_UNMEASURED = 0,\n"
        "    HEW_CABI_OWNERSHIP_NONE = 1,\n"
        "    HEW_CABI_OWNERSHIP_BORROWED = 2,\n"
        "    HEW_CABI_OWNERSHIP_FRESH = 3,\n"
        "    HEW_CABI_OWNERSHIP_OWNED = 4,\n"
        "    HEW_CABI_OWNERSHIP_RETAINED = 5\n};\n\n"
        "struct hew_cabi_manifest_row {\n"
        "    const char *symbol;\n    const char *signature;\n"
        "    const char *availability;\n    const char *classification;\n"
        "    const char *nul;\n    const char *extent;\n"
        "    enum hew_cabi_manifest_ownership ownership;\n"
        "    const char *release_symbol;\n};\n\n"
        + array("hew_cabi_manifest_functions", document["functions"])
        + "\n"
        + array("hew_cabi_manifest_statics", document["statics"])
        # C counts the rows: two merges that each add one would otherwise agree on
        # the same wrong number without a conflict.
        + "".join(
            f"\n#define HEW_CABI_MANIFEST_{kind}_COUNT "
            f"(sizeof hew_cabi_manifest_{rows} / sizeof hew_cabi_manifest_{rows}[0])\n"
            for kind, rows in (("FUNCTION", "functions"), ("STATIC", "statics"))
        )
        + "\n#endif\n"
    )
    return clang_format(unformatted)


def source_maps(
    expected: dict[str, Any],
) -> dict[str, dict[str, dict[str, str]]]:
    maps = {target: {"functions": {}, "statics": {}} for target in TARGETS}
    for kind in ("functions", "statics"):
        for row in expected[kind]:
            for target, signature in row["signature"].items():
                maps[target][kind][row["symbol"]] = signature
    return maps


def validate_manifest(document: dict[str, Any], expected: dict[str, Any]) -> list[str]:
    errors: list[str] = []
    if document.get("version") != 1:
        errors.append("manifest version must be 1")
    expected_maps = source_maps(expected)
    required_fields = {
        "symbol",
        "signature",
        "availability",
        "nul",
        "extent",
        "classification",
        "ownership",
    }
    for kind in ("functions", "statics"):
        rows = document.get(kind)
        if not isinstance(rows, list):
            errors.append(f"manifest {kind} must be an array")
            continue
        by_symbol: dict[str, dict[str, Any]] = {}
        for row in rows:
            if not isinstance(row, dict) or not isinstance(row.get("symbol"), str):
                errors.append(f"manifest {kind} row has no symbol")
                continue
            symbol = row["symbol"]
            if symbol in by_symbol:
                errors.append(f"manifest {kind} `{symbol}` is duplicated")
                continue
            by_symbol[symbol] = row
            if "release_symbol" in row:
                errors.append(
                    f"manifest {kind} `{symbol}` must not declare top-level release_symbol"
                )
            unsupported = sorted(set(row) - required_fields)
            if unsupported:
                errors.append(
                    f"manifest {kind} `{symbol}` has unsupported manifest fields: "
                    + ", ".join(unsupported)
                )
        for target in TARGETS:
            source = expected_maps[target][kind]
            manifest = {
                symbol: row
                for symbol, row in by_symbol.items()
                if target in row.get("availability", [])
            }
            missing = sorted(set(source) - set(manifest))
            extra = sorted(set(manifest) - set(source))
            if missing or extra:
                pieces = []
                if missing:
                    pieces.append("source-only: " + ", ".join(missing))
                if extra:
                    pieces.append("manifest-only: " + ", ".join(extra))
                errors.append(f"{target} {kind} exports differ: " + "; ".join(pieces))
            for symbol in sorted(set(source) & set(manifest)):
                signature = manifest[symbol].get("signature", {}).get(target)
                if signature != source[symbol]:
                    errors.append(
                        f"{target} {kind} signature mismatch for `{symbol}`: "
                        f"expected {source[symbol]!r}, found {signature!r}"
                    )
        expected_by_symbol = {row["symbol"]: row for row in expected[kind]}
        for symbol in sorted(set(by_symbol) & set(expected_by_symbol)):
            row = by_symbol[symbol]
            for field in required_fields - {
                "symbol",
                "signature",
                "availability",
            }:
                if row.get(field) != expected_by_symbol[symbol][field]:
                    errors.append(
                        f"manifest {kind} `{symbol}` {field} mismatch: "
                        f"expected {expected_by_symbol[symbol][field]!r}, found {row.get(field)!r}"
                    )
            if row.get("availability") != expected_by_symbol[symbol]["availability"]:
                errors.append(f"manifest {kind} `{symbol}` availability is stale")
    return errors


def compile_header(header: Path) -> list[str]:
    source = (
        '#include "hew_cabi_surface.h"\n'
        "int main(void) {\n"
        "    return (int)(HEW_CABI_MANIFEST_FUNCTION_COUNT + HEW_CABI_MANIFEST_STATIC_COUNT);\n"
        "}\n"
    )
    with tempfile.TemporaryDirectory() as directory:
        directory_path = Path(directory)
        source_path = directory_path / "manifest.c"
        object_path = directory_path / "manifest.o"
        source_path.write_text(source, encoding=SOURCE_ENCODING)
        result = subprocess.run(
            [
                "cc",
                "-std=c11",
                "-Werror",
                "-Wpedantic",
                "-I",
                str(header.parent),
                "-c",
                str(source_path),
                "-o",
                str(object_path),
            ],
            check=False,
            capture_output=True,
            text=True,
        )
    if result.returncode:
        return ["generated C header does not compile:\n" + result.stderr.strip()]
    return []


def main(argv: list[str] | None = None) -> int:
    args = parse_args(argv)
    try:
        expected = expected_manifest()
        codegen_abi, c_records = codegen_abi_text(
            ROOT, function_source(), split_arguments, balanced_end
        )
    except (OSError, RuntimeError, ValueError) as error:
        print(f"ERROR: cannot generate source census: {error}", file=sys.stderr)
        return 1
    if args.write:
        args.manifest.parent.mkdir(parents=True, exist_ok=True)
        args.header.parent.mkdir(parents=True, exist_ok=True)
        args.manifest.write_text(canonical_json(expected), encoding=SOURCE_ENCODING)
        args.header.write_text(header_text(expected), encoding=SOURCE_ENCODING)
        if args.manifest == MANIFEST:
            CODEGEN_ABI.write_text(codegen_abi, encoding=SOURCE_ENCODING)
            C_RECORDS.write_text(c_records, encoding=SOURCE_ENCODING)
        return 0
    try:
        document = json.loads(args.manifest.read_text(encoding=SOURCE_ENCODING))
    except (OSError, json.JSONDecodeError) as error:
        print(f"ERROR: cannot read manifest: {error}", file=sys.stderr)
        return 1
    errors = validate_manifest(document, expected)
    if args.check:
        if args.manifest == MANIFEST:
            for path, contents in ((CODEGEN_ABI, codegen_abi), (C_RECORDS, c_records)):
                if (
                    not path.is_file()
                    or path.read_text(encoding=SOURCE_ENCODING) != contents
                ):
                    errors.append(
                        f"{path.relative_to(ROOT)} is stale; run scripts/generate-cabi-surface.py --write"
                    )
        if canonical_json(document) != canonical_json(expected):
            errors.append(
                "manifest is stale; run scripts/generate-cabi-surface.py --write"
            )
        try:
            actual_header = args.header.read_text(encoding=SOURCE_ENCODING)
        except OSError as error:
            errors.append(f"cannot read generated C header: {error}")
        else:
            expected_header = header_text(expected)
            if actual_header != expected_header:
                errors.append(
                    "generated C header is stale; run scripts/generate-cabi-surface.py --write"
                )
            else:
                errors.extend(compile_header(args.header))
    for error in errors:
        print(f"ERROR: {error}", file=sys.stderr)
    return int(bool(errors))


if __name__ == "__main__":
    raise SystemExit(main())
