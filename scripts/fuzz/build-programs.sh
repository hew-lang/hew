#!/usr/bin/env bash
#
# build-programs.sh CRATE... OUT — build the programs that the continuous fuzz
# service runs, one folder in OUT per crate.
#
# The service has too little memory and disk to build them itself, so it
# downloads what .github/workflows/fuzz-programs.yml makes with this script.
# Each folder holds the programs and `commit`, the revision they came from.
#
# CRATE is a crate with a cargo-fuzz folder, `hew-oracle` for the compiler and
# its library, or `hew-native`, which needs `hew-oracle` in the same OUT.
# LLVM's clang and lld must come first on PATH.
set -euo pipefail

if (($# < 2)); then
    echo "usage: $0 CRATE... OUT" >&2
    exit 2
fi

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
mkdir -p "${!#}"
out="$(cd "${!#}" && pwd)"
crates=("${@:1:$#-1}")
cargo_home="${CARGO_HOME:-$HOME/.cargo}"
target="$(rustc -vV | sed -n 's/^host: //p')"
cd "$root"

RUSTFLAGS="-Clink-arg=-Wl,--compress-debug-sections=zlib"
# hew-cli's programs outgrow the reach of an arm64 call, which GNU ld refuses.
RUSTFLAGS+=" -Clink-arg=-fuse-ld=lld"
# The service names a crash after the file and line that failed, so these paths
# must stay as they are: a new prefix would report every known crash again.
RUSTFLAGS+=" --remap-path-prefix=$root=/var/lib/hew-fuzz/src"
RUSTFLAGS+=" --remap-path-prefix=$cargo_home=/var/lib/hew-fuzz/.cargo"
export RUSTFLAGS
# The compiler and the targets that run it read the standard library here.
export HEW_STD="$root/std"

build_cargo_fuzz() {
    local crate dir="$out/$1" name names
    crate="$(dirname "$(ls "$root"/*/"$1"/Cargo.toml)")"
    (cd "$crate" && cargo fuzz build -s none -a --codegen-units 1 \
        --fuzz-dir "$crate/fuzz" --target-dir "$root/target/fuzz-programs")
    names="$(cd "$crate" && cargo fuzz list --fuzz-dir "$crate/fuzz")"
    for name in $names; do
        cp "target/fuzz-programs/$target/release/$name" "$dir/"
        # One empty input shows that the program runs and has its coverage.
        if ! (cd "$scratch" && "$dir/$name" -runs=1 >"$name.log" 2>&1) ||
            ! grep -H --label="$name" 'inline 8-bit counters' <"$scratch/$name.log"; then
            cat "$scratch/$name.log" >&2
            return 1
        fi
    done
}

build_oracle() {
    cargo build -p hew-native -p hew-cli --profile release-lib --target-dir target/fuzz-oracle
    cp target/fuzz-oracle/release-lib/hew "$out/hew-oracle/hew"
    cp target/fuzz-oracle/release-lib/libhew_native.a "$out/hew-oracle/libhew.a"
    "$out/hew-oracle/hew" --version
}

build_native() {
    local program="$out/hew-native/fuzz_stdlib_text"
    mkdir -p "$scratch/sdk/bin" "$scratch/sdk/lib"
    cp "$out/hew-oracle/hew" "$scratch/sdk/bin/"
    cp "$out/hew-oracle/libhew.a" "$scratch/sdk/lib/"
    HEW_SANITIZE_ADDRESS=1 "$scratch/sdk/bin/hew" build \
        --emit-obj --opt-level 2 --emit-llvm --export-c fuzz_input=hxfuzz_input \
        runtime/hew-native/fuzz/stdlib_text.hew -o "$scratch/fuzz_stdlib_text.o"
    clang -O1 -g -fno-omit-frame-pointer -Wno-override-module \
        -fsanitize=fuzzer-no-link -c "$scratch/fuzz_stdlib_text.ll" \
        -o "$scratch/fuzz_stdlib_text.fuzz.o"
    clang -std=c11 -O1 -g -fno-omit-frame-pointer -fsanitize=fuzzer,address \
        -I runtime/hew-cabi/include -I "$scratch" \
        runtime/hew-native/fuzz/fuzz_targets/fuzz_stdlib_text.c \
        "$scratch/fuzz_stdlib_text.fuzz.o" "$scratch/sdk/lib/libhew.a" \
        -lpthread -lm -ldl -lrt -Wl,--compress-debug-sections=zlib -o "$program"
    (cd "$scratch" && "$program" -runs=1)
}

for crate in "${crates[@]}"; do
    scratch="$(mktemp -d)"
    trap 'rm -rf "$scratch"' EXIT
    rm -rf "${out:?}/$crate"
    mkdir "$out/$crate"
    case "$crate" in
    hew-oracle) build_oracle ;;
    hew-native) build_native ;;
    *) build_cargo_fuzz "$crate" ;;
    esac
    git rev-parse HEAD >"$out/$crate/commit"
    rm -rf "$scratch"
    du -sh "$out/$crate"
done
