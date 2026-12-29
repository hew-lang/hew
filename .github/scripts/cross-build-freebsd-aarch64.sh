#!/usr/bin/env bash
# Cross-build the Hew compiler and runtime for FreeBSD aarch64, on FreeBSD
# x86_64, and pack them with what they need to compile a program.
#
# usage: cross-build-freebsd-aarch64.sh <output.tar.gz>
#
# Run as root from the checkout, with LLVM, rustup-init and pkg configured.
# HEW_LLVM_VERSION is the LLVM major version and HEW_LLVM_PREFIX_VAR the
# variable that llvm-sys reads its location from.
set -euxo pipefail

output="$PWD/$1"
work="$HOME/cross"
sysroot="$work/sysroot"
target=aarch64-unknown-freebsd
llvm="/usr/local/llvm$HEW_LLVM_VERSION"
release="$(freebsd-version -u | sed 's/-p[0-9]*$//')"
mkdir -p "$sysroot" "$work/bin" "$work/llvm/bin"

# The target's C library and headers, then its LLVM libraries.
fetch -o "$work/base.txz" "https://download.freebsd.org/releases/arm64/aarch64/$release/base.txz"
tar -xf "$work/base.txz" -C "$sysroot" ./lib ./usr/lib ./usr/include
rm "$work/base.txz"
pkg -o ABI="FreeBSD:${release%%.*}:aarch64" -o IGNORE_OSVERSION=yes \
    -R /usr/local/etc/pkg/repos -r "$sysroot" \
    install -y -I -r FreeBSD "llvm$HEW_LLVM_VERSION" libffi libxml2

for driver in cc c++; do
    cat >"$work/bin/target-$driver" <<EOF
#!/bin/sh
exec /usr/bin/$driver --target=aarch64-unknown-freebsd${release%-RELEASE} --sysroot=$sysroot "\$@"
EOF
done
# llvm-sys and hew-codegen-rs are built for the target, and for the host by
# hew-cli's build script. Cargo tells every build script which one it serves.
# The target's llvm-config cannot run here, but the same package's can.
cat >"$work/llvm/bin/llvm-config" <<EOF
#!/bin/sh
case "\$TARGET" in
    $target) $llvm/bin/llvm-config "\$@" | sed "s,$llvm,$sysroot$llvm,g" ;;
    *) exec $llvm/bin/llvm-config "\$@" ;;
esac
EOF
# hew-runtime compiles its C sources with this clang, for either target.
cat >"$work/llvm/bin/clang" <<EOF
#!/bin/sh
case "\$TARGET" in
    $target) exec $llvm/bin/clang --sysroot=$sysroot "\$@" ;;
    *) exec $llvm/bin/clang "\$@" ;;
esac
EOF
chmod +x "$work"/bin/* "$work"/llvm/bin/*

channel="$(awk -F'"' '/^[[:space:]]*channel[[:space:]]*=/ { print $2; exit }' rust-toolchain.toml)"
/usr/local/bin/rustup-init -y --no-modify-path --profile minimal \
    --default-toolchain "$channel" --component rust-src
export PATH="$HOME/.cargo/bin:$PATH"

export "$HEW_LLVM_PREFIX_VAR=$work/llvm"
export CARGO_TARGET_DIR="$work/target"
export CC_aarch64_unknown_freebsd="$work/bin/target-cc"
export CXX_aarch64_unknown_freebsd="$work/bin/target-c++"
export CARGO_TARGET_AARCH64_UNKNOWN_FREEBSD_LINKER="$work/bin/target-cc"
# LLVM and AWS-LC call the compiler runtime's atomics, and rustc links without
# the C compiler's default libraries.
export CARGO_TARGET_AARCH64_UNKNOWN_FREEBSD_RUSTFLAGS="-Lnative=$sysroot/usr/local/lib -Clink-arg=-lgcc"
# Rust publishes no standard library for this target.
RUSTC_BOOTSTRAP=1 cargo build -Zbuild-std=std,panic_abort --locked \
    -p hew-cli -p hew-lib --profile release-lib --target "$target"

package="$work/freebsd-aarch64"
built="$CARGO_TARGET_DIR/$target/release-lib"
mkdir -p "$package/bin" "$package/lib" "$package/pkg-lib"
cp "$built/hew" "$package/bin/"
cp "$built/libhew_native.a" "$package/lib/libhew.a"
cp -R std "$package/std"
# The libraries the compiler loads that FreeBSD does not include, and theirs.
pending=("$package/bin/hew")
while ((${#pending[@]})); do
    file="${pending[0]}"
    pending=("${pending[@]:1}")
    while read -r library; do
        if [[ -e "$sysroot/usr/local/lib/$library" && ! -e "$package/pkg-lib/$library" ]]; then
            cp -L "$sysroot/usr/local/lib/$library" "$package/pkg-lib/"
            pending+=("$package/pkg-lib/$library")
        fi
    done < <(readelf -d "$file" | sed -n 's/.*NEEDED.*\[\(.*\)\].*/\1/p')
done
file "$package/bin/hew"

tar -C "$work" -czf "$output" freebsd-aarch64
cd "$(dirname "$output")"
sha256sum "$(basename "$output")" >"$(basename "$output").sha256"
