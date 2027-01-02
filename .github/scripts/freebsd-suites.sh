#!/usr/bin/env bash
# One part of the FreeBSD suites, run as a normal user in the guest that
# .github/actions/freebsd-guest prepares.
#
# usage: freebsd-suites.sh compiler | tests
#        freebsd-suites.sh nextest <shard> <shards>      shards count from 1
#        freebsd-suites.sh acceptance <shard> <shards>   shards count from 0
#
# `compiler` and `tests` leave compiler.tar.zst and nextest.tar.zst in the
# checkout. `nextest` expects both there, and `acceptance` the first.
set -euxo pipefail

export HOME=/home/hew-ci
test "$(id -u)" -ne 0
git config --global --add safe.directory "$PWD"
test "$(git rev-parse HEAD)" = "$HEW_SOURCE_SHA"

# Install the repository-pinned toolchain and WASI standard library through
# rustup, matching the other full-suite hosts.
channel="$(awk -F'"' '/^[[:space:]]*channel[[:space:]]*=/ { print $2; exit }' rust-toolchain.toml)"
/usr/local/bin/rustup-init -y --no-modify-path --profile minimal \
    --default-toolchain "$channel" --target wasm32-wasip1
# Child processes get absolute executables instead of depending on the SSH
# login environment.
export PATH="$HOME/.cargo/bin:$HEW_LLVM/bin:/usr/local/bin:/usr/local/sbin:/usr/bin:/usr/sbin:/bin:/sbin"
export CARGO="$HOME/.cargo/bin/cargo"
export PYTHON=/usr/local/bin/python3.12
export MAKE=gmake
export NEXTEST_SKIP_PORTABLE=1
rustc --version | grep -q "^rustc $channel "

# cargo-nextest is not in FreeBSD pkg yet.
# shellcheck source=/dev/null
. tools/toolchain.env
nextest="cargo-nextest-$NEXTEST_VERSION-x86_64-unknown-freebsd.tar.gz"
.github/scripts/retry-download.sh fetch -o "$HOME/$nextest" \
    "https://github.com/nextest-rs/nextest/releases/download/cargo-nextest-$NEXTEST_VERSION/$nextest"
echo "$NEXTEST_SHA256_FREEBSD_X64  $HOME/$nextest" | sha256sum -c -
tar -xzf "$HOME/$nextest" -C "$HOME/.cargo/bin"

llvm-config --version
wasmtime --version
wasm-ld --version
node --version
gdb --version

# A single checkout needs neither incremental state nor debug sections.
export CARGO_INCREMENTAL=0 CARGO_PROFILE_DEV_DEBUG=0
export TMPDIR="$HOME/scratch"
# Some tests crash a program on purpose. A core file lands in the checkout at the
# program's full address-space size, and copying a few of them back breaks off.
ulimit -c 0

part="$1"
shard="${2-}" shards="${3-}"
strict=
if [[ "$HEW_RELEASE_GATE" == true ]]; then strict=-strict; fi

unpack() {
    # -P: `target` is a link out of the checkout, and tar must follow it.
    tar --zstd -xPf "$1.tar.zst"
    rm "$1.tar.zst"
}

report() {
    mkdir -p ci-reports
    cp "$1" ci-reports/
}

status=0
case "$part" in
compiler)
    gmake hew-native HOST_BUILD_ARGS="--config .github/ci-compiler.toml -p xtask"
    gmake wasm-runtime-debug XTASK_BIN=target/debug/xtask
    .github/scripts/pack-compiler.sh compiler.tar.zst
    ;;
tests)
    gmake nextest-archive NEXTEST_ARCHIVE=nextest.tar.zst
    # hew-cabi is excluded from the workspace run because its cfg(test)
    # runtime stubs collide with hew-runtime's real symbols at link time.
    gmake test-cabi || status=$?
    report target/nextest/ci-cabi/junit.xml
    ;;
nextest)
    # The test archive holds the unoptimized compiler that Cargo built
    # beside the test programs. The shared compiler replaces it.
    unpack nextest
    unpack compiler
    cargo fetch --locked
    # Default features include "full" (profiler + quic), so all QUIC
    # transport tests run without an explicit flag.
    gmake "test-weighted$strict" XTASK_BIN=target/debug/xtask \
        NEXTEST_SHARD="$shard" NEXTEST_SHARDS="$shards" || status=$?
    # The nightly's report holds known failures to their ledger.
    if [[ -n "$strict" ]]; then
        report target/nextest/ci/junit.xml
    else
        report target/nextest/ci/ratchet.xml
    fi
    ;;
acceptance)
    unpack compiler
    gmake -o hew-native core-acceptance XTASK_BIN=target/debug/xtask \
        CORE_ACCEPTANCE_ARGS="--partition $shard/$shards" || status=$?
    if [[ "$shard" == 0 ]]; then
        gmake -o hew-native test-hew-ratchet XTASK_BIN=target/debug/xtask || status=$?
        report target/hew-test-reports/hew-suite-ratchet.xml
    fi
    ;;
*)
    echo "unknown part $part" >&2
    exit 1
    ;;
esac
exit "$status"
