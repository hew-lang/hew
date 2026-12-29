#!/usr/bin/env bash
# Pack the debug compiler, its runtimes and xtask for other jobs of the same
# platform, which unpack them at the repository root.
#
# usage: pack-compiler.sh <output.tar.zst>
set -euo pipefail

# Cargo's top-level outputs, without the Rust libraries and dependency files
# that only another Cargo build reads.
{
    find target/debug -maxdepth 1 \( -type f -o -type l \) \
        ! -name '.*' ! -name '*.d' ! -name '*.rlib'
    sed 's|^|target/wasm32-wasip1/debug/|' scripts/wasi-sdk-files.txt
} | tr -d '\r' >compiler-files.txt
tar -cf - -T compiler-files.txt | zstd -T0 -3 -q -o "$1"
ls -l "$1"
