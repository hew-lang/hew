#!/usr/bin/env bash
set -euo pipefail
# .gitattributes pins LF; strip CR anyway so a CRLF checkout cannot
# leak "\r" into exported values.
pin="$(tr -d '\r' <"$(dirname "${BASH_SOURCE[0]}")/../../../llvm-version.env")"
eval "$(grep -E '^[A-Z0-9_]+=[^[:space:]]*$' <<<"${pin}")"
for name in LLVM_MAJOR LLVM_SERIES LLVM_VERSION; do
    [ -n "${!name:-}" ] || {
        echo "::error::${name} missing from llvm-version.env"
        exit 1
    }
done
prefix_var="LLVM_SYS_${LLVM_SERIES//./}_PREFIX"
{
    grep -E '^[A-Z0-9_]+=' <<<"${pin}"
    echo "LLVM_SYS_PREFIX_VAR=${prefix_var}"
} >>"$GITHUB_ENV"
{
    echo "major=${LLVM_MAJOR}"
    echo "series=${LLVM_SERIES}"
    echo "version=${LLVM_VERSION}"
    echo "prefix-var=${prefix_var}"
} >>"$GITHUB_OUTPUT"
