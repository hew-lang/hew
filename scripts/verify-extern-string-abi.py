#!/usr/bin/env python3
"""Check that every std `extern "C"` declaration agrees with its Rust definition.

A `.hew` extern that the compiler does not intercept is lowered through the
generic extern path, where a `string` value is one managed `*HewString` handle
and a `bytes` value is a `*const BytesTriple`. A Rust definition that spells
either slot as a C character buffer reads the allocation header as text, so the
mismatch is a runtime fault rather than a link error: nothing else in the build
compares the two sides.

The three TCP entry points and the standard input line read are the
exceptions: codegen rewrites the TCP calls to the `hew_checked_tcp_*` /
`hew_async_tcp_*` adapters, which take the managed handle and copy it for the
raw transport call, and the stdin read to its waiting operation, whose result
is taken as managed bytes. A suspending operation without a direct export is
realized by its submission export, which borrows the same arguments, and a
resume adapter that writes its result. The closed Encoding family uses checked exports:
constructors append a result layout and status pointer, and in-place mutations
append a status pointer. Their ordinary arguments keep the managed carriers.
A growth that a heap budget can refuse, such as a protobuf string field, is
realized by its `_checked` export, which takes the same arguments.
Padding is realized by `hew_string_pad_checked`, which takes the side as a
flag and appends a status pointer.
"""

from __future__ import annotations

import re
import sys
from collections import defaultdict
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
RUST_CRATES = (
    "runtime/hew-std",
    "runtime/hew-runtime",
    "runtime/hew-cabi",
    "runtime/hew-native",
)
CARRIER = {"string": "HewString", "bytes": "BytesTriple"}
ENCODING_PREFIX = "hew_data_"

# Declarations codegen realizes through a managed-string adapter rather than a
# direct call to the named symbol, with the adapter that owns the conversion.
ADAPTED = {
    "hew_tcp_listen": "hew_checked_tcp_listen",
    "hew_tcp_connect": "hew_async_tcp_connect",
    "hew_stdin_read_line": "hew_async_stdin_read_line / hew_async_io_take_bytes",
    "hew_string_pad_left": "hew_string_pad_checked",
    "hew_string_pad_right": "hew_string_pad_checked",
}

EXTERN_BLOCK = re.compile(r'extern\s+"C"\s*\{')
HEW_DECL = re.compile(r"fn\s+(\w+)\s*\((.*)\)\s*(->\s*[^;]+)?;")
RUST_DEF = re.compile(
    r"#\[(?:unsafe\()?no_mangle\)?\]\s*(?:(?:#\[[^\]]*\]|//[^\n]*)\s*)*"
    r'(?:pub\s+)?(?:unsafe\s+)?extern\s+"C"\s+fn\s+(\w+)\s*\(([^)]*)\)\s*(->\s*[^{]+)?\{',
    re.S,
)


def split_params(text: str) -> list[str]:
    """Split a parameter list on top-level commas."""
    parts: list[str] = []
    depth = 0
    current = ""
    for char in text:
        if char in "<([":
            depth += 1
        if char in ">)]":
            depth -= 1
        if char == "," and depth == 0:
            parts.append(current)
            current = ""
        else:
            current += char
    if current.strip():
        parts.append(current)
    return [part.strip() for part in parts if part.strip()]


def hew_declarations() -> dict[str, tuple[str, int, list[str], str]]:
    """Every extern declaration in `std/`, by symbol."""
    declarations: dict[str, tuple[str, int, list[str], str]] = {}
    for path in sorted((ROOT / "std").rglob("*.hew")):
        inside = False
        depth = 0
        buffered = ""
        first_line = 0
        for number, line in enumerate(path.read_text().splitlines(), 1):
            code = line.split("//")[0].strip()
            if not inside:
                if EXTERN_BLOCK.match(code):
                    inside = True
                    depth = 1
                continue
            depth += code.count("{") - code.count("}")
            if depth <= 0:
                inside = False
                continue
            if not code:
                continue
            if not buffered:
                first_line = number
            buffered += " " + code
            if not buffered.rstrip().endswith(";"):
                continue
            declared = HEW_DECL.search(buffered)
            if declared:
                params = [
                    param.split(":", 1)[-1].strip()
                    for param in split_params(declared.group(2))
                ]
                result = (declared.group(3) or "").replace("->", "").strip()
                declarations[declared.group(1)] = (
                    str(path.relative_to(ROOT)),
                    first_line,
                    params,
                    result,
                )
            buffered = ""
    return declarations


def rust_definitions() -> dict[str, tuple[str, list[str], str]]:
    """Every `#[no_mangle] extern "C"` definition in the linked crates."""
    definitions: dict[str, tuple[str, list[str], str]] = {}
    for crate in RUST_CRATES:
        for path in sorted((ROOT / crate / "src").rglob("*.rs")):
            source = path.read_text()
            for defined in RUST_DEF.finditer(source):
                params = [
                    param.split(":", 1)[-1].strip()
                    for param in split_params(" ".join(defined.group(2).split()))
                ]
                result = " ".join((defined.group(3) or "").replace("->", "").split())
                definitions[defined.group(1)] = (
                    str(path.relative_to(ROOT)),
                    params,
                    result,
                )
    return definitions


def submission_exports() -> dict[str, str]:
    """The submission export of every suspending operation, by source symbol."""
    source = (ROOT / "compiler/hew-types/src/runtime_call/async_io.rs").read_text()

    def arms(function: str) -> dict[str, str]:
        body = source.split(f"fn {function}(self)", 1)[1].split("\n    }\n", 1)[0]
        return {
            operation: symbol
            for pattern, symbol in re.findall(
                r'((?:Self::\w+\s*\|?\s*)+)=> \{?\s*"(\w+)"', body
            )
            for operation in re.findall(r"Self::(\w+)", pattern)
        }

    symbols, submissions = arms("c_symbol"), arms("submit_symbol")
    return {symbols[operation]: submissions[operation] for operation in symbols}


def check_signatures(
    declarations: dict[str, tuple[str, int, list[str], str]],
    definitions: dict[str, tuple[str, list[str], str]],
    submissions: dict[str, str] | None = None,
) -> dict[str, list[str]]:
    """Compare source carriers with their direct or checked physical exports."""
    submissions = submissions or {}
    failures: dict[str, list[str]] = defaultdict(list)
    for symbol, (hew_file, hew_line, params, result) in sorted(declarations.items()):
        carriers = [
            (index, CARRIER[param])
            for index, param in enumerate(params)
            if param in CARRIER
        ]
        result_carrier = CARRIER.get(result)
        if not carriers and not result_carrier:
            continue
        if symbol in ADAPTED:
            continue
        encoding = symbol.startswith(ENCODING_PREFIX)
        physical = f"{symbol}_checked" if encoding else symbol
        if physical not in definitions and f"{symbol}_checked" in definitions:
            physical = f"{symbol}_checked"
        if physical not in definitions and symbol in submissions:
            physical = submissions[symbol]
            result_carrier = None
        defined = definitions.get(physical)
        if defined is None:
            failures["(no Rust definition found)"].append(
                f"{physical}   [{hew_file}:{hew_line}]"
            )
            continue
        rust_file, rust_params, rust_result = defined
        wrong: list[str] = []
        if encoding:
            allocating = result not in ("", "()")
            suffix = (
                ["*const HewValueLayout", "*mut i32"] if allocating else ["*mut i32"]
            )
            expected_count = len(params) + len(suffix)
            if len(rust_params) != expected_count:
                wrong.append(
                    f"has {len(rust_params)} params, want {expected_count} "
                    "including checked publication slots"
                )
            for offset, expected in enumerate(suffix, len(params)):
                actual = (
                    rust_params[offset] if offset < len(rust_params) else "<missing>"
                )
                if re.sub(r"\s+", "", actual) != expected.replace(" ", ""):
                    wrong.append(f"param{offset} is {actual}, want {expected}")
            if not allocating and rust_result not in ("", "()"):
                wrong.append(f"in-place result is {rust_result}, want void")
            elif allocating:
                value = "Hew" + symbol.split("_", 2)[1].title() + "Value"
                expected = "*mut " + CARRIER.get(result, value)
                if re.sub(r"\s+", "", rust_result) != expected.replace(" ", ""):
                    wrong.append(f"result is {rust_result or 'void'}, want {expected}")
        for index, carrier in carriers:
            actual = rust_params[index] if index < len(rust_params) else "<missing>"
            if carrier not in actual:
                wrong.append(f"param{index} is {actual}, want *const {carrier}")
        if result_carrier and result_carrier not in rust_result:
            wrong.append(
                f"result is {rust_result or 'void'}, want *mut {result_carrier}"
            )
        if wrong:
            failures[rust_file].append(
                f"{physical}: {'; '.join(wrong)}   [{hew_file}:{hew_line}]"
            )
    return failures


def main() -> int:
    declarations = hew_declarations()
    failures = check_signatures(declarations, rust_definitions(), submission_exports())

    if not failures:
        print(
            f"verify-extern-string-abi: {len(declarations)} std extern declarations agree "
            f"with their Rust definitions ({len(ADAPTED)} reach them through an adapter)"
        )
        return 0

    print("verify-extern-string-abi: FAIL", file=sys.stderr)
    for rust_file in sorted(failures):
        print(f"  {rust_file}", file=sys.stderr)
        for row in failures[rust_file]:
            print(f"    {row}", file=sys.stderr)
    print(
        "\nA `string` slot is one managed `*HewString` handle and a `bytes` slot is a\n"
        "`*const BytesTriple`; see runtime/hew-std/src/uuid.rs for the shape.",
        file=sys.stderr,
    )
    return 1


if __name__ == "__main__":
    sys.exit(main())
