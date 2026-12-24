#!/usr/bin/env bash
# End-to-end package-manager consumer proof: explicit local publish setup ->
# user-facing `hew pkg install --offline` -> lock/materialization -> compiler
# check/run. Locally published packages are cache entries, so consuming them
# must opt into cache-only resolution rather than treating a registry miss as
# permission to fall back online.
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
# shellcheck source=scripts/lib/cargo-output-dir.sh
# shellcheck disable=SC1091
source "${ROOT}/scripts/lib/cargo-output-dir.sh"
CARGO_DEBUG_DIR="$(cargo_debug_dir "${ROOT}")"
HEW_INPUT="${HEW_BIN:-${CARGO_DEBUG_DIR}/hew}"

fail() {
    echo "FAIL package-install: $*" >&2
    exit 1
}

absolute_command_path() {
    local candidate="$1"

    # The harness executes tools after changing into isolated fixture directories.
    # Anchor caller-relative overrides before any of those directory changes.
    case "${candidate}" in
    /*) printf '%s\n' "${candidate}" ;;
    *) printf '%s/%s\n' "$(pwd -P)" "${candidate}" ;;
    esac
}

HEW="$(absolute_command_path "${HEW_INPUT}")"

require_binary() {
    local bin="$1"
    if [[ ! -x "${bin}" ]]; then
        fail "missing executable ${bin}; run the Makefile target so build prerequisites are present"
    fi
}

run_in() {
    local dir="$1"
    local name="$2"
    shift 2
    local log="${TMP}/logs/${name}.log"
    if ! (cd "${dir}" && "$@") >"${log}" 2>&1; then
        cat "${log}" >&2
        fail "${name} exited non-zero"
    fi
}

assert_contains() {
    local path="$1"
    local needle="$2"
    if ! grep -Fq "${needle}" "${path}"; then
        echo "Expected ${path} to contain: ${needle}" >&2
        echo "--- ${path} ---" >&2
        cat "${path}" >&2
        fail "missing expected file content"
    fi
}

assert_output() {
    local consumer="$1"
    local expected="$2"
    local name="$3"
    local actual="${TMP}/logs/${name}.out"
    local stderr="${TMP}/logs/${name}.err"
    if ! (cd "${consumer}" && "${HEW}" run main.hew) >"${actual}" 2>"${stderr}"; then
        cat "${stderr}" >&2
        fail "${name}: hew run exited non-zero"
    fi
    printf '%s\n' "${expected}" >"${TMP}/logs/${name}.expected"
    if ! diff -u "${TMP}/logs/${name}.expected" "${actual}"; then
        fail "${name}: stdout mismatch"
    fi
}

last_segment() {
    local package="$1"
    printf '%s\n' "${package##*.}"
}

write_package() {
    local dir="$1"
    local package="$2"
    local version="$3"
    local value="$4"
    local entry
    entry="$(last_segment "${package}")"
    mkdir -p "${dir}"
    cat >"${dir}/hew.toml" <<EOF_MANIFEST
[package]
name = "${package}"
version = "${version}"
edition = "2026"
description = "package-install e2e fixture"
authors = ["Hew Contributors"]
license = "MIT OR Apache-2.0"
EOF_MANIFEST
    cat >"${dir}/${entry}.hew" <<EOF_SOURCE
pub fn answer() -> i64 {
    ${value}
}
EOF_SOURCE
}

write_consumer() {
    local dir="$1"
    local package="$2"
    local version="$3"
    local module
    module="$(last_segment "${package}")"
    mkdir -p "${dir}"
    cat >"${dir}/hew.toml" <<EOF_MANIFEST
[package]
name = "consumer"
version = "0.1.0"
edition = "2026"
description = "package-install e2e consumer"
authors = ["Hew Contributors"]
license = "MIT OR Apache-2.0"

[dependencies]
"${package}" = "${version}"
EOF_MANIFEST
    cat >"${dir}/main.hew" <<EOF_SOURCE
import ${package};

fn main() {
    println(f"{${module}.answer()}");
}
EOF_SOURCE
}

expect_check_failure() {
    local dir="$1"
    local name="$2"
    local needle="$3"
    local output
    shift 3
    if output="$(cd "${dir}" && "${HEW}" check main.hew "$@" 2>&1)"; then
        echo "${output}" >&2
        fail "${name}: hew check unexpectedly succeeded"
    fi
    if ! grep -Fq "${needle}" <<<"${output}"; then
        echo "${output}" >&2
        fail "${name}: missing expected diagnostic: ${needle}"
    fi
}

expect_install_failure() {
    local dir="$1"
    local name="$2"
    local needle="$3"
    shift 3
    local output
    if output="$(cd "${dir}" && "${HEW}" pkg install "$@" 2>&1)"; then
        echo "${output}" >&2
        fail "${name}: hew pkg install unexpectedly succeeded"
    fi
    if ! grep -Fq "${needle}" <<<"${output}"; then
        echo "${output}" >&2
        fail "${name}: missing expected install diagnostic: ${needle}"
    fi
}

require_binary "${HEW}"

TMP="$(mktemp -d "${TMPDIR:-/tmp}/hew-package-install.XXXXXX")"
trap 'rm -rf "${TMP}"' EXIT
mkdir -p "${TMP}/logs"

NATIVE_RUSTUP_HOME="${RUSTUP_HOME:-${HOME}/.rustup}"
NATIVE_CARGO_HOME="${CARGO_HOME:-${HOME}/.cargo}"
export HOME="${TMP}/home"
mkdir -p "${HOME}"

run_in "${TMP}" keygen "${HEW}" pkg key generate

adder_pkg="${TMP}/pkgs/adder-0.1.0"
write_package "${adder_pkg}" "acme.adder" "0.1.0" "42"
run_in "${adder_pkg}" publish-adder "${HEW}" pkg publish --local

consumer="${TMP}/consumer"
write_consumer "${consumer}" "acme.adder" "0.1.0"
run_in "${consumer}" install-adder "${HEW}" pkg install --offline
test -f "${consumer}/hew.lock" || fail "hew.lock was not written"
assert_contains "${consumer}/hew.lock" 'name = "acme.adder"'
assert_contains "${consumer}/hew.lock" 'version = "0.1.0"'
test -f "${consumer}/.hew/packages/acme/adder/hew.toml" ||
    fail "project-local package manifest was not materialized"
test -f "${consumer}/.hew/packages/acme/adder/adder.hew" ||
    fail "project-local package entry source was not materialized"
run_in "${consumer}" check-adder "${HEW}" check main.hew
assert_output "${consumer}" "42" "run-adder"
echo "PASS package-install minimal consumer"

# `--local` keeps the dry run offline; a remote dry run queries the registry.
run_in "${consumer}" publish-dependent "${HEW}" pkg publish --local --dry-run
assert_contains "${TMP}/logs/publish-dependent.log" "Would publish consumer@0.1.0"
printf 'owned input\n' >"${consumer}/.hew/owned.txt"
cat >"${consumer}/main.hew" <<'EOF_SOURCE'
import acme.adder;
fn main() {
    println(adder.answer());
    print(include_str!(".hew/owned.txt"));
}
EOF_SOURCE
if (cd "${consumer}" && "${HEW}" pkg publish --local --dry-run) >"${TMP}/logs/publish-excluded-input.log" 2>&1; then
    fail "publishing an excluded owned input unexpectedly succeeded"
fi
assert_contains "${TMP}/logs/publish-excluded-input.log" "E_PUBLISH_MISSING_INPUT"
assert_contains "${TMP}/logs/publish-excluded-input.log" "owned.txt"
echo "PASS package-install dependent publication preserves owned-input refusal"

missing_consumer="${TMP}/missing-consumer"
write_consumer "${missing_consumer}" "acme.missing" "0.1.0"
expect_check_failure "${missing_consumer}" "missing package" "acme.missing" --offline
echo "PASS package-install missing rejection"

traversal_consumer="${TMP}/traversal-consumer"
mkdir -p "${traversal_consumer}"
cat >"${traversal_consumer}/hew.toml" <<EOF_MANIFEST
[package]
name = "traversal_consumer"
version = "0.1.0"
edition = "2026"

[dependencies]
"evil::../../../tmp/pwned" = "1.0.0"
EOF_MANIFEST
expect_install_failure \
    "${traversal_consumer}" \
    "traversal package name" \
    "invalid package name \`evil::../../../tmp/pwned\`"
echo "PASS package-install traversal dependency rejection"

# `publish --local` above created the default registry's cache namespace;
# plant the broken package in that same namespace.
default_namespace=""
for namespace in "${HOME}"/.hew/packages/.registries/*/; do
    default_namespace="${namespace%/}"
done
test -n "${default_namespace}" ||
    fail "local publish did not create a registry cache namespace"
broken_registry="${default_namespace}/acme.broken/0.1.0"
mkdir -p "${broken_registry}"
printf 'not valid {{{\n' >"${broken_registry}/hew.toml"
broken_consumer="${TMP}/broken-consumer"
write_consumer "${broken_consumer}" "acme.broken" "0.1.0"
expect_install_failure \
    "${broken_consumer}" \
    "malformed package" \
    "cannot read installed manifest for \`acme.broken@0.1.0\`" \
    --offline
echo "PASS package-install malformed rejection"

versioned_v1="${TMP}/pkgs/versioned-0.1.0"
versioned_v2="${TMP}/pkgs/versioned-0.2.0"
write_package "${versioned_v1}" "acme.versioned" "0.1.0" "101"
write_package "${versioned_v2}" "acme.versioned" "0.2.0" "202"
run_in "${versioned_v1}" publish-versioned-v1 "${HEW}" pkg publish --local
run_in "${versioned_v2}" publish-versioned-v2 "${HEW}" pkg publish --local

versioned_consumer="${TMP}/versioned-consumer"
write_consumer "${versioned_consumer}" "acme.versioned" "0.1.0"
run_in "${versioned_consumer}" install-versioned-v1 "${HEW}" pkg install --offline
assert_contains "${versioned_consumer}/hew.lock" 'name = "acme.versioned"'
assert_contains "${versioned_consumer}/hew.lock" 'version = "0.1.0"'
run_in "${versioned_consumer}" check-versioned-v1 "${HEW}" check main.hew
assert_output "${versioned_consumer}" "101" "run-versioned-v1"
stale_target="${TMP}/installed-versioned-v1"
cp -RL "${versioned_consumer}/.hew/packages/acme/versioned" "${stale_target}"

write_consumer "${versioned_consumer}" "acme.versioned" "0.2.0"
run_in "${versioned_consumer}" install-versioned-v2 "${HEW}" pkg install --offline
assert_contains "${versioned_consumer}/hew.lock" 'name = "acme.versioned"'
assert_contains "${versioned_consumer}/hew.lock" 'version = "0.2.0"'
run_in "${versioned_consumer}" check-versioned-v2 "${HEW}" check main.hew
assert_output "${versioned_consumer}" "202" "run-versioned-v2"

stale_link="${versioned_consumer}/.hew/packages/acme/versioned"
rm -rf "${stale_link}"
mkdir -p "$(dirname "${stale_link}")"
if ! ln -s "${stale_target}" "${stale_link}" 2>/dev/null; then
    cp -R "${stale_target}" "${stale_link}"
fi
# A package tree that does not match the lock is installed again.
run_in "${versioned_consumer}" check-stale "${HEW}" check --offline main.hew
assert_output "${versioned_consumer}" "202" "run-stale"
echo "PASS package-install version matrix"

# `--offline` always resolves fresh from the cache and never hard-pins to
# hew.lock: a path dependency's own manifest can add a new dependency
# without the root manifest's direct requirements changing at all, and
# `--offline` must still pick it up from the cache rather than treating the
# (root-manifest-wise unchanged) lock as authoritative and failing to
# resolve a package that is actually present. Regression coverage for
# hew-lang/hew#3540's review: an earlier draft reused a lock deemed "fresh"
# by a check that only compares the root manifest's direct requirements,
# so a transitive dependency added under a path package went unnoticed and
# `--offline` exited 1 for a package that was in the cache.
baz_pkg="${TMP}/pkgs/baz-1.0.0"
qux_pkg="${TMP}/pkgs/qux-1.0.0"
write_package "${baz_pkg}" "acme.baz" "1.0.0" "1"
write_package "${qux_pkg}" "acme.qux" "1.0.0" "2"
run_in "${baz_pkg}" publish-baz "${HEW}" pkg publish --local
run_in "${qux_pkg}" publish-qux "${HEW}" pkg publish --local

bar_src="${TMP}/pkgs/bar-src"
mkdir -p "${bar_src}"
cat >"${bar_src}/hew.toml" <<EOF_MANIFEST
[package]
name = "bar"
version = "0.1.0"
edition = "2026"

[dependencies]
"acme.baz" = "1.0.0"
EOF_MANIFEST
cat >"${bar_src}/bar.hew" <<'EOF_SOURCE'
import acme.baz;

pub fn answer() -> i64 {
    baz.answer()
}
EOF_SOURCE

transitive_consumer="${TMP}/transitive-consumer"
mkdir -p "${transitive_consumer}"
cat >"${transitive_consumer}/hew.toml" <<EOF_MANIFEST
[package]
name = "transitive_consumer"
version = "0.1.0"
edition = "2026"

[dependencies]
bar = { version = "0.1.0", path = "../pkgs/bar-src" }
EOF_MANIFEST
cat >"${transitive_consumer}/main.hew" <<'EOF_SOURCE'
import bar;

fn main() {
    println(f"{bar.answer()}");
}
EOF_SOURCE
run_in "${transitive_consumer}" install-transitive-1 "${HEW}" pkg install --offline
assert_contains "${transitive_consumer}/hew.lock" 'name = "acme.baz"'
assert_output "${transitive_consumer}" "1" "run-transitive-1"

# bar gains a dependency on qux; the root manifest's requirement on `bar`
# itself (a path dependency) does not change.
cat >"${bar_src}/hew.toml" <<EOF_MANIFEST
[package]
name = "bar"
version = "0.1.0"
edition = "2026"

[dependencies]
"acme.baz" = "1.0.0"
"acme.qux" = "1.0.0"
EOF_MANIFEST
run_in "${transitive_consumer}" install-transitive-2 "${HEW}" pkg install --offline
assert_contains "${transitive_consumer}/hew.lock" 'name = "acme.qux"'
echo "PASS package-install offline resolves a transitive dependency added under a path package"

# `--offline` must also pick up a republished package's new content rather
# than hard-failing on a checksum recorded from a previous run: republishing
# the same name@version locally (a routine local-development action) is not
# the same claim `--locked` makes about reproducing a checked-in graph.
foo_v1="${TMP}/pkgs/foo-content-v1"
write_package "${foo_v1}" "acme.foo" "1.0.0" "7"
run_in "${foo_v1}" publish-foo-v1 "${HEW}" pkg publish --local

foo_consumer="${TMP}/foo-consumer"
write_consumer "${foo_consumer}" "acme.foo" "1.0.0"
run_in "${foo_consumer}" install-foo-1 "${HEW}" pkg install --offline
assert_output "${foo_consumer}" "7" "run-foo-1"

foo_v1_again="${TMP}/pkgs/foo-content-v1-again"
write_package "${foo_v1_again}" "acme.foo" "1.0.0" "8"
run_in "${foo_v1_again}" publish-foo-v1-again "${HEW}" pkg publish --local
run_in "${foo_consumer}" install-foo-2 "${HEW}" pkg install --offline
assert_output "${foo_consumer}" "8" "run-foo-2"
echo "PASS package-install offline resolves a republished package by content"

# hew-lang/hew#3233: `hew pkg install --offline` must not unconditionally
# rewrite an already-current hew.lock. Two offline installs in a row with
# nothing changed leave the lockfile byte-identical.
noop_consumer="${TMP}/noop-consumer"
write_consumer "${noop_consumer}" "acme.baz" "1.0.0"
run_in "${noop_consumer}" install-noop-1 "${HEW}" pkg install --offline
lock_before="$(cat "${noop_consumer}/hew.lock")"
run_in "${noop_consumer}" install-noop-2 "${HEW}" pkg install --offline
lock_after="$(cat "${noop_consumer}/hew.lock")"
if [[ "${lock_before}" != "${lock_after}" ]]; then
    fail "hew.lock changed on a no-op offline install"
fi
assert_contains "${TMP}/logs/install-noop-2.log" "hew.lock is already up to date"
echo "PASS package-install offline install is a no-op when nothing changed"

# Local publication retains the archive that native source compilation reads;
# exercise the ordinary package commands through a real linked Rust function.
native_pkg="${TMP}/pkgs/localnative"
write_package "${native_pkg}" "acme.localnative" "0.1.0" "0"
mkdir -p "${native_pkg}/native"
cat >>"${native_pkg}/hew.toml" <<'EOF_NATIVE_MANIFEST'

[native]
crate = "native"
EOF_NATIVE_MANIFEST
cat >"${native_pkg}/native/Cargo.toml" <<'EOF_NATIVE_CARGO'
[workspace]
[package]
name = "local_native_probe"
version = "0.1.0"
edition = "2021"
[lib]
path = "lib.rs"
crate-type = ["staticlib"]
EOF_NATIVE_CARGO
cat >"${native_pkg}/native/lib.rs" <<'EOF_NATIVE_RUST'
#[no_mangle]
pub extern "C" fn local_native_answer() -> i64 {
    42
}
EOF_NATIVE_RUST
cat >"${native_pkg}/localnative.hew" <<'EOF_NATIVE_HEW'
extern "C" {
    fn local_native_answer() -> i64;
}

pub fn answer() -> i64 {
    unsafe { local_native_answer() }
}
EOF_NATIVE_HEW
run_in "${native_pkg}" publish-native env \
    RUSTUP_HOME="${NATIVE_RUSTUP_HOME}" CARGO_HOME="${NATIVE_CARGO_HOME}" \
    "${HEW}" pkg publish --local
native_consumer="${TMP}/native-consumer"
write_consumer "${native_consumer}" "acme.localnative" "0.1.0"
run_in "${native_consumer}" install-native "${HEW}" pkg install --offline
assert_contains "${native_consumer}/hew.lock" 'source = "local"'
run_in "${native_consumer}" install-native-locked "${HEW}" pkg install --locked
run_in "${native_consumer}" build-native env \
    RUSTUP_HOME="${NATIVE_RUSTUP_HOME}" CARGO_HOME="${NATIVE_CARGO_HOME}" \
    "${HEW}" build -o "${native_consumer}/native-consumer"
"${native_consumer}/native-consumer" >"${TMP}/logs/run-native.out"
printf '42\n' >"${TMP}/logs/run-native.expected"
diff -u "${TMP}/logs/run-native.expected" "${TMP}/logs/run-native.out"
echo "PASS package-install local native source builds and executes from its locked archive"
