#!/usr/bin/env bash
# Install the single PR compiler build where Make's source gates expect it.
set -euo pipefail

if [[ $# -ne 1 ]]; then
    echo "usage: $0 <compiled-hew-linux.tar.zst>" >&2
    exit 2
fi

archive="$1"
stage="$(mktemp -d)"
trap 'rm -rf "$stage"' EXIT
tar --zstd -xf "$archive" -C "$stage"
mkdir -p target/debug target/wasm32-wasip1/debug
# -P keeps the versioned link beside the shared runtime.
cp -P --remove-destination "$stage"/compiled-hew/debug/* target/debug/
while IFS= read -r file; do
    install -m 644 "$stage/compiled-hew/wasm32-wasip1/debug/$file" target/wasm32-wasip1/debug/
done <"$(dirname "$0")/wasi-sdk-files.txt"
