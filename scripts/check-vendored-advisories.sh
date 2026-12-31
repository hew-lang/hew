#!/usr/bin/env bash
# Check vendored crates against the RustSec advisories.
#
# cargo-deny matches advisories only to crates that come from a registry, so
# a crate patched to a path under vendor/ is never reported. Resolve the same
# versions from crates.io in a scratch crate and check that instead.

set -euo pipefail

cd "$(dirname "${BASH_SOURCE[0]}")/.."

vendored="$(cargo metadata --all-features --locked --format-version 1 |
    jq -r '(.workspace_root + "/vendor/") as $vendor
        | .packages[]
        | select(.manifest_path | startswith($vendor))
        | "\(.name) = \"=\(.version)\""')"

patches="$(grep -cE '^[A-Za-z0-9_-]+ = \{ path = "vendor/' Cargo.toml || true)"
if [[ "$(grep -c . <<<"${vendored}" || true)" -ne "${patches}" ]]; then
    echo "error: Cargo.toml patches ${patches} crate(s) to vendor/, but the build uses:" >&2
    echo "${vendored:-none}" >&2
    exit 1
fi
if [[ -z "${vendored}" ]]; then
    exit 0
fi

scratch="$(mktemp -d)"
trap 'rm -rf "${scratch}"' EXIT
mkdir "${scratch}/src"
touch "${scratch}/src/lib.rs"
cat >"${scratch}/Cargo.toml" <<EOF
[package]
name = "vendored-advisories"
version = "0.0.0"
edition = "2021"
publish = false

[dependencies]
${vendored}
EOF

echo "Checking vendored crates:"
echo "${vendored}"
cargo deny --manifest-path "${scratch}/Cargo.toml" --all-features \
    check --config deny.toml advisories --deny warnings
