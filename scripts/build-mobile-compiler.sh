#!/usr/bin/env bash
# Build the Hew compiler as a library for a phone app (see hew-embed/README.md).
#
#   scripts/build-mobile-compiler.sh android <arm64-v8a|armeabi-v7a|x86_64>
#   scripts/build-mobile-compiler.sh ios <arm64|arm64-simulator>
#
# Writes target/mobile/<platform>/<arch>/: `libhew_embed.so` and its debug copy
# for Android, `libhew_embed.a` for iOS, and `hew_embed.h`.
#
# LLVM and LLD are built once per architecture, with only the WebAssembly
# backend, and kept in target/mobile/llvm-*. Set LLVM_SOURCE_DIR to a checkout
# or unpacked source release of the version in llvm-version.env, and for
# Android set ANDROID_NDK_ROOT.
set -euo pipefail

repo="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
# llvm-version.env is plain KEY=value lines; nothing to follow.
# shellcheck source=/dev/null
. "${repo}/llvm-version.env"

usage() {
    sed -n '4,5s/^# *//p' "${BASH_SOURCE[0]}" >&2
    exit 2
}
[ $# = 2 ] || usage
platform=$1 arch=$2
source_dir="${LLVM_SOURCE_DIR:?set LLVM_SOURCE_DIR to the LLVM ${LLVM_VERSION} source}"
build="${repo}/target/mobile/llvm-${platform}-${arch}"
prefix="${build}/prefix"
out="${repo}/target/mobile/${platform}/${arch}"

case "${platform}" in
android)
    ndk="${ANDROID_NDK_ROOT:?set ANDROID_NDK_ROOT to an Android NDK}"
    api=26
    case "${arch}" in
    arm64-v8a) triple=aarch64-linux-android clang=aarch64-linux-android ;;
    armeabi-v7a) triple=armv7-linux-androideabi clang=armv7a-linux-androideabi ;;
    x86_64) triple=x86_64-linux-android clang=x86_64-linux-android ;;
    *) usage ;;
    esac
    tools=("${ndk}"/toolchains/llvm/prebuilt/*/bin)
    bin="${tools[0]}"
    cc="${bin}/${clang}${api}-clang" cxx="${bin}/${clang}${api}-clang++" ar="${bin}/llvm-ar"
    platform_args=(
        "-DCMAKE_TOOLCHAIN_FILE=${ndk}/build/cmake/android.toolchain.cmake"
        "-DANDROID_ABI=${arch}" "-DANDROID_PLATFORM=android-${api}" -DANDROID_STL=c++_static
    )
    cxx_library=c++_static
    ;;
ios)
    case "${arch}" in
    arm64) triple=aarch64-apple-ios sdk=iphoneos version_flag=-miphoneos-version-min ;;
    arm64-simulator) triple=aarch64-apple-ios-sim sdk=iphonesimulator version_flag=-mios-simulator-version-min ;;
    *) usage ;;
    esac
    # Exported for cargo below. LLVM's build also compiles host tools, and clang
    # would take the variable to mean that those are for iOS too.
    deployment_target="${IPHONEOS_DEPLOYMENT_TARGET:-26.0}"
    unset IPHONEOS_DEPLOYMENT_TARGET
    cc="$(xcrun --sdk "${sdk}" --find clang)" cxx="$(xcrun --sdk "${sdk}" --find clang++)" ar="$(xcrun --sdk "${sdk}" --find ar)"
    platform_args=(
        -DCMAKE_SYSTEM_NAME=iOS -DCMAKE_MACOSX_BUNDLE=OFF "-DCMAKE_OSX_SYSROOT=${sdk}" -DCMAKE_OSX_ARCHITECTURES=arm64
        "-DCMAKE_OSX_DEPLOYMENT_TARGET=${deployment_target}"
        "-DCMAKE_CXX_FLAGS=${version_flag}=${deployment_target}"
        # LLVM passes GNU linker flags to every system it does not know as Darwin,
        # including when it links these two shared libraries, which no app uses.
        -DLLVM_NO_DEAD_STRIP=ON
        -DLLVM_TOOL_REMARKS_SHLIB_BUILD=OFF -DLLVM_TOOL_LTO_BUILD=OFF
    )
    cxx_library=c++
    ;;
*) usage ;;
esac

if [ ! -x "${prefix}/bin/llvm-config" ]; then
    cmake -S "${source_dir}/llvm" -B "${build}" -G Ninja "${platform_args[@]}" \
        -DCMAKE_BUILD_TYPE=MinSizeRel -DCMAKE_INSTALL_PREFIX="${prefix}" \
        -DLLVM_ENABLE_PROJECTS=lld -DLLVM_TARGETS_TO_BUILD=WebAssembly \
        -DLLVM_DEFAULT_TARGET_TRIPLE=wasm32-unknown-wasi -DLLVM_ENABLE_ASSERTIONS=OFF \
        -DLLVM_ENABLE_ZLIB=OFF -DLLVM_ENABLE_ZSTD=OFF -DLLVM_ENABLE_LIBXML2=OFF \
        -DLLVM_ENABLE_LIBEDIT=OFF -DLLVM_ENABLE_PLUGINS=OFF -DLLVM_ENABLE_BINDINGS=OFF \
        -DLLVM_BUILD_TOOLS=OFF -DLLVM_INCLUDE_TESTS=OFF -DLLVM_INCLUDE_BENCHMARKS=OFF \
        -DLLVM_INCLUDE_EXAMPLES=OFF -DLLVM_INCLUDE_DOCS=OFF
    ninja -C "${build}" llvm-libraries lldWasm lldCommon llvm-config
    ninja -C "${build}" install-llvm-headers install-llvm-libraries
    cp "${build}"/lib/liblldWasm.a "${build}"/lib/liblldCommon.a "${prefix}/lib/"
    cp -R "${source_dir}/lld/include/lld" "${prefix}/include/"
    # llvm-sys and hew-codegen-rs run llvm-config, so the prefix gets the one
    # CMake built for this machine. It describes whatever prefix it sits in.
    mkdir -p "${prefix}/bin"
    # hew-runtime compiles its C sources with the `clang` beside it.
    printf '#!/bin/sh\nexec "%s" "$@"\n' "${cc}" >"${prefix}/bin/clang"
    chmod +x "${prefix}/bin/clang"
    cp "${build}/NATIVE/bin/llvm-config" "${prefix}/bin/"
fi

env_triple="${triple//-/_}"
upper_triple="$(printf '%s' "${env_triple}" | tr '[:lower:]' '[:upper:]')"
export "CC_${env_triple}=${cc}" "CXX_${env_triple}=${cxx}" "AR_${env_triple}=${ar}"
export "CARGO_TARGET_${upper_triple}_LINKER=${cc}"
export "LLVM_SYS_${LLVM_SERIES//./}_PREFIX=${prefix}" HEW_LLD_PREFIX="${prefix}"
export CXXSTDLIB="${cxx_library}"
[ "${platform}" != ios ] || export IPHONEOS_DEPLOYMENT_TARGET="${deployment_target}"
rustup target add "${triple}"
cargo rustc --manifest-path "${repo}/Cargo.toml" --release --target "${triple}" \
    -p hew-embed --lib --features lld --crate-type staticlib
library="$("${repo}/scripts/cargo-output-dir.py" --root)/${triple}/release/libhew_embed.a"

mkdir -p "${out}"
cp "${repo}/hew-embed/include/hew_embed.h" "${out}/"
if [ "${platform}" = ios ]; then
    cp "${library}" "${out}/"
    exit
fi
# Exporting only the C interface lets the linker drop everything it cannot
# reach, including the native runtime's own C functions.
printf '{ global: hew_embed_*; local: *; };\n' >"${out}/exports.map"
"${cxx}" -shared -o "${out}/libhew_embed.debug.so" -static-libstdc++ \
    -Wl,-soname,libhew_embed.so -Wl,--version-script="${out}/exports.map" \
    -Wl,--undefined-glob='hew_embed_*' -Wl,--gc-sections -Wl,--icf=safe -Wl,-z,max-page-size=16384 \
    "${library}" -llog -ldl -lm
"${bin}/llvm-strip" --strip-all -o "${out}/libhew_embed.so" "${out}/libhew_embed.debug.so"
