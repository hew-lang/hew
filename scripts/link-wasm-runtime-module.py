"""Link the WASI runtime and standard library into one shared wasm module.

A program built with `hew build --target wasm32-wasi --link=dynamic` imports
its runtime calls
from this module, so a page or app downloads the runtime once and each
program as a few kilobytes. The module exports every `hew_*` symbol the
archives define, plus the C helpers generated code can call. It carries a
`hew.runtime` custom section naming its exact build; a side module records
the identity it was checked against, and a loader refuses a pair that differs.
"""

import argparse
import hashlib
import pathlib
import subprocess
import sys
import tempfile
import tomllib

# C symbols LLVM lowers generated code to on wasm32: 128-bit integer
# arithmetic, the libm calls behind float intrinsics, and the C library entry
# points codegen names directly. `hew build --link=dynamic` refuses a
# program that imports anything the runtime module does not export, so a
# missing name fails the build that needs it.
C_EXPORTS = (
    "abort",
    "memcmp",
    "memcpy",
    "memmove",
    "memset",
    "__ashlti3",
    "__ashrti3",
    "__divti3",
    "__lshrti3",
    "__modti3",
    "__multi3",
    "__muloti4",
    "__udivti3",
    "__umodti3",
    "acos",
    "asin",
    "atan",
    "atan2",
    "cbrt",
    "cos",
    "cosh",
    "exp",
    "exp2",
    "expm1",
    "fma",
    "fmax",
    "fmin",
    "fmod",
    "hypot",
    "log",
    "log10",
    "log1p",
    "log2",
    "pow",
    "round",
    "sin",
    "sinh",
    "tan",
    "tanh",
    "acosf",
    "asinf",
    "atan2f",
    "atanf",
    "cosf",
    "expf",
    "fmaf",
    "fmodf",
    "logf",
    "powf",
    "roundf",
    "sinf",
    "tanf",
)

# The side module and its loader need the runtime's linear memory, its
# function table (grown to hold the program's functions), the shadow stack
# pointer and an allocator for the program's static data.
LOADER_EXPORTS = ("malloc", "free", "__wasm_call_ctors", "__stack_pointer")

SECTION_NAME = b"hew.runtime"


def archive_symbols(archive: pathlib.Path) -> set[str]:
    """Defined external symbols, from the archive's own symbol index."""
    data = archive.read_bytes()
    if not data.startswith(b"!<arch>\n"):
        raise ValueError(f"{archive} is not an ar archive")
    header = data[8:68]
    name = header[:16].decode().strip()
    size = int(header[48:58])
    body = data[68 : 68 + size]
    if name == "/":
        width = 4
    elif name == "/SYM64/":
        width = 8
    else:
        raise ValueError(f"{archive} has no symbol index")
    count = int.from_bytes(body[:width], "big")
    names = body[width + count * width :].split(b"\0")[:count]
    return {symbol.decode() for symbol in names}


def rust_lld() -> list[str]:
    """The linker rustc itself uses for wasm32, so the module links the
    archives with the LLVM that produced them."""
    sysroot = subprocess.run(
        ["rustc", "--print", "sysroot"], check=True, capture_output=True, text=True
    ).stdout.strip()
    host = subprocess.run(
        ["rustc", "--print", "host-tuple"], check=True, capture_output=True, text=True
    ).stdout.strip()
    return [str(pathlib.Path(sysroot) / "lib/rustlib" / host / "bin/rust-lld"), "-flavor", "wasm"]


def leb128(value: int) -> bytes:
    out = bytearray()
    while True:
        byte = value & 0x7F
        value >>= 7
        if value:
            out.append(byte | 0x80)
        else:
            out.append(byte)
            return bytes(out)


def custom_section(name: bytes, payload: bytes) -> bytes:
    body = leb128(len(name)) + name + payload
    return b"\x00" + leb128(len(body)) + body


def workspace_version(root: pathlib.Path) -> str:
    with (root / "Cargo.toml").open("rb") as manifest:
        return tomllib.load(manifest)["workspace"]["package"]["version"]


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--lib-dir", type=pathlib.Path, required=True)
    parser.add_argument("--output", type=pathlib.Path, required=True)
    args = parser.parse_args()

    archives = [args.lib_dir / name for name in ("libhew_std.a", "libhew_runtime.a")]
    libc = args.lib_dir / "libwasi_libc.a"
    missing = [str(path) for path in [*archives, libc] if not path.is_file()]
    if missing:
        print(f"error: missing WASI archives: {', '.join(missing)}", file=sys.stderr)
        return 1

    symbols = sorted(
        {name for archive in archives for name in archive_symbols(archive) if name.startswith("hew_")}
    )
    with tempfile.TemporaryDirectory() as scratch:
        response = pathlib.Path(scratch) / "exports.rsp"
        lines = [f"--export={name}" for name in [*symbols, *LOADER_EXPORTS]]
        lines += [f"--export-if-defined={name}" for name in C_EXPORTS]
        response.write_text("\n".join(lines) + "\n")
        linked = pathlib.Path(scratch) / "runtime.wasm"
        subprocess.run(
            [
                *rust_lld(),
                "--no-entry",
                "--export-table",
                "--growable-table",
                "--strip-all",
                "-z",
                "stack-size=1048576",
                "--stack-first",
                f"@{response}",
                *archives,
                libc,
                "-o",
                linked,
            ],
            check=True,
        )
        module = linked.read_bytes()

    root = pathlib.Path(__file__).resolve().parent.parent
    digest = hashlib.sha256(module).hexdigest()[:32]
    identity = f"hew-runtime {workspace_version(root)} {digest}".encode()
    args.output.parent.mkdir(parents=True, exist_ok=True)
    args.output.write_bytes(module + custom_section(SECTION_NAME, identity))
    print(f"{args.output}: {len(symbols)} hew exports, {identity.decode()}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
