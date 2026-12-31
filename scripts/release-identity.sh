#!/usr/bin/env bash
# Check that every committed release identity names the same version, then
# print the release tag.
#
# Usage: scripts/release-identity.sh [TAG]
#   TAG  expected release tag (for example v0.6.0-rc6). Without it, the tag is
#        derived from the workspace version.
#   RELEASE_NOTES_OPTIONAL=1  downgrade missing release notes to a warning, for
#        dry runs of the release machinery from an ordinary branch.
#
# The checked identities are the workspace version in Cargo.toml, the
# tracked npm package versions, docs/syntax-data.json and
# the curated notes at docs/releases/<tag>.md. hew-pkg/src/trust.rs must list
# the official registry's key and its spare, and changes/ must be empty, because
# its entries belong in CHANGELOG.md and BREAKING.md by then. Release
# validation runs this before building and the release gate runs it on the
# release branch, so a mismatch fails before a tag exists.
set -euo pipefail

root="$(cd "$(dirname "$0")/.." && pwd)"
cd "${root}"

json_version() {
    python3 -c 'import json, sys; print(json.load(open(sys.argv[1]))["version"])' "$1"
}

version="$(awk -F'"' '/^\[workspace\.package\]/ { section = 1; next } /^\[/ { section = 0 } section && /^version[[:space:]]*=/ { print $2; exit }' Cargo.toml)"
if [[ -z "${version}" ]]; then
    echo "::error::Cargo.toml has no [workspace.package] version" >&2
    exit 1
fi
tag="${1:-v${version}}"

status=0
fail() {
    echo "::error::$*" >&2
    status=1
}

if ! [[ "${tag}" =~ ^v[0-9]+\.[0-9]+\.[0-9]+(-[0-9A-Za-z.-]+)?$ ]]; then
    fail "release tag ${tag} is not v<SemVer>"
fi
[[ "${tag}" == "v${version}" ]] || fail "release tag ${tag} does not match Cargo.toml version ${version}"

sandbox_version="$(json_version hew-sandbox-vm/package.json)"
[[ "${sandbox_version}" == "${version}" ]] || fail "hew-sandbox-vm/package.json version ${sandbox_version} does not match ${version}"

browser_version="$(json_version hew-browser-compiler/package.json)"
wasm_host_version="$(json_version hew-wasm-host/package.json)"
[[ "${browser_version}" == "${version}" ]] || fail "hew-browser-compiler/package.json version ${browser_version} does not match ${version}"
[[ "${wasm_host_version}" == "${version}" ]] || fail "hew-wasm-host/package.json version ${wasm_host_version} does not match ${version}"

syntax_version="$(json_version docs/syntax-data.json)"
[[ "${syntax_version}" == "${version}" ]] || fail "docs/syntax-data.json version ${syntax_version} does not match ${version}"

if [[ ! -s "docs/releases/${tag}.md" ]]; then
    if [[ "${RELEASE_NOTES_OPTIONAL:-}" == 1 ]]; then
        echo "::warning::release notes docs/releases/${tag}.md are missing or empty" >&2
    else
        fail "release notes docs/releases/${tag}.md are missing or empty"
    fi
fi

entries="$(find changes -name '*.md' ! -name README.md | sort)"
if [[ -n "${entries}" ]]; then
    if [[ "${RELEASE_NOTES_OPTIONAL:-}" == 1 ]]; then
        echo "::warning::changes/ still has entries; a release runs 'make changes' first" >&2
    else
        fail "changes/ still has entries; run 'make changes' to move them into CHANGELOG.md and BREAKING.md: ${entries//$'\n'/ }"
    fi
fi

# A final release records its migration steps in BREAKING.md, even when there
# are none. Release candidates fold into the final release's section.
if [[ "${tag}" =~ ^v[0-9]+\.[0-9]+\.[0-9]+$ ]]; then
    breaking_problem=""
    if [[ ! -f BREAKING.md ]]; then
        breaking_problem="BREAKING.md is missing"
    elif ! grep -Eq "^## Hew ${version//./\\.}[[:space:]]*$" BREAKING.md; then
        breaking_problem="BREAKING.md has no '## Hew ${version}' section; list this release's breaking changes there or write 'No breaking changes.'"
    elif grep -Eiq '^## \[?Unreleased\]?[[:space:]]*$' BREAKING.md; then
        breaking_problem="BREAKING.md still has an '## Unreleased' section; move its entries under '## Hew ${version}'"
    fi
    if [[ -n "${breaking_problem}" ]]; then
        if [[ "${RELEASE_NOTES_OPTIONAL:-}" == 1 ]]; then
            echo "::warning::${breaking_problem}" >&2
        else
            fail "${breaking_problem}"
        fi
    fi
fi

# hew refuses official packages that no listed key vouches for, so a release
# carries the registry's key and its spare.
registry_keys="$(grep -Eo '^    "SHA256:[A-Za-z0-9+/]{43}"' hew-pkg/src/trust.rs | sort -u | wc -l || true)"
if [[ $((registry_keys)) -lt 2 ]]; then
    keys_problem="hew-pkg/src/trust.rs lists $((registry_keys)) different official registry keys, not the key in use and its spare"
    if [[ "${RELEASE_NOTES_OPTIONAL:-}" == 1 ]]; then
        echo "::warning::${keys_problem}" >&2
    else
        fail "${keys_problem}"
    fi
fi

[[ "${status}" -eq 0 ]] || exit "${status}"
echo "${tag}"
