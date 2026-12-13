#!/usr/bin/env bash
# Ubuntu 24.04 installation verification script.
# Tests that all expected files are in place and the full compile+run pipeline works.
#
# Usage: ./installers/docker/test-install.sh [--timeout SECS]
#        --timeout  Timeout in seconds for `hew run` (default: 60)
#        -h, --help Show this help
set -euo pipefail

TIMEOUT=60

_usage() {
    awk '
        NR == 1 { next }
        /^#/ { sub(/^# ?/, ""); print; next }
        { exit }
    ' "$0"
    exit 0
}

while [[ $# -gt 0 ]]; do
    case "$1" in
    --timeout)
        TIMEOUT="$2"
        shift 2
        ;;
    -h | --help)
        _usage
        ;;
    *)
        echo "Unknown option: $1" >&2
        exit 1
        ;;
    esac
done

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck disable=SC1091  # dynamic path resolved at runtime via BASH_SOURCE
source "${SCRIPT_DIR}/../../scripts/lib/timeout.sh"

echo "==> Verifying hew installation on Ubuntu 24.04"
echo ""

# 1. Binaries
echo "--- Binaries"
test -x /usr/local/bin/hew && echo "  hew: ok"

# 2. Combined library
echo ""
echo "--- Combined library"
test -f /usr/local/lib/libhew.a && echo "  libhew.a: ok"

# Link a guest in the published image without a Rust toolchain.
echo 'fn main() { println("hello from WASI"); }' >/work/guest.hew
/usr/local/bin/hew build --target wasm32-wasi /work/guest.hew -o /work/guest.wasm
test -s /work/guest.wasm

# 3. Stdlib sources
echo ""
echo "--- Stdlib sources"
test -f /usr/local/share/hew/std/string.hew && echo "  std/string.hew: ok"
test -f /usr/local/share/hew/std/fs.hew && echo "  std/fs.hew: ok"
test -d /usr/local/share/hew/std/net && echo "  std/net/: ok"
hew_count=$(find /usr/local/share/hew/std -name "*.hew" | wc -l)
echo "  total .hew files: $hew_count"

# 4. Full compile + link + run via hew run
# This exercises: module resolution → type-check → hew-codegen (MLIR) → C linker → execute
echo ""
echo "--- Full compile + run (hew run)"
if run_with_timeout "$TIMEOUT" /usr/local/bin/hew run /work/test.hew; then
    echo "  hew run: ok"
else
    status=$?
    if [[ "$status" -eq 124 || "$status" -eq 137 ]]; then
        echo "  hew run: timed out after ${TIMEOUT}s" >&2
    fi
    exit "$status"
fi

# 5. A program linked against the shared runtime finds it through the loader
# cache (the image's runtime is in /usr/local/lib), with no run path to it.
echo ""
echo "--- Dynamic runtime linking (hew build --link=dynamic)"
dynamic_dir="$(mktemp -d)"
/usr/local/bin/hew build --link=dynamic /work/test.hew -o "$dynamic_dir/test-dynamic"
if run_with_timeout "$TIMEOUT" "$dynamic_dir/test-dynamic"; then
    echo "  --link=dynamic: ok"
else
    status=$?
    echo "  --link=dynamic: failed with status $status" >&2
    exit "$status"
fi

echo ""
echo "==> All checks passed on Ubuntu 24.04."
