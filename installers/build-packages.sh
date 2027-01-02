#!/usr/bin/env bash
# shellcheck disable=SC2012
# installers/build-packages.sh — Build all Hew installer packages from source.
#
# Run from the repository root:
#   installers/build-packages.sh [OPTIONS]
#
# OPTIONS
#   --version VERSION    Release version (default: read from workspace Cargo.toml)
#   --skip-build         Skip cargo/cmake build; use existing dist/ tarball
#   --arch ARCH          Target arch: x86_64 (default) or aarch64
#   --only FORMAT[,...]  Build only these formats (comma-separated list)
#   -h / --help          Show this help
#
# FORMATS
#   tarball   Build binary tarball from source (always runs unless --skip-build)
#   debian    Debian/Ubuntu .deb  (requires Docker)
#   rpm       Fedora/RHEL .rpm    (requires Docker)
#   arch      Arch Linux .pkg.tar.zst (requires Docker)
#   alpine    Alpine .apk         (requires Docker)
#   docker    Container image     (requires Docker)
#   shell     Syntax-check install.sh
#   ps1       Syntax-check install.ps1 (requires pwsh)
#
# OUTPUT
#   dist/hew-v{VERSION}-linux-{ARCH}.tar.gz
#   dist/hew_{VERSION}-1_{DEB_ARCH}.deb
#   dist/hew-{VERSION}-1.{RPM_ARCH}.rpm
#   dist/hew-bin-{VERSION}-1-{ARCH}.pkg.tar.zst
#   dist/hew-{VERSION}.apk
#   Local Docker image tagged hew:local-{VERSION}

set -euo pipefail

# ── Paths ────────────────────────────────────────────────────────────────────
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_DIR="$(cd "${SCRIPT_DIR}/.." && pwd)"
DIST_DIR="${REPO_DIR}/dist"

# ── Option defaults ───────────────────────────────────────────────────────────
VERSION=""
TARGET_ARCH="$(uname -m)" # x86_64 or aarch64
SKIP_BUILD=false
ONLY=""

# ── Tracking ─────────────────────────────────────────────────────────────────
RESULTS=() # entries: "ok|skip|fail:FORMAT:MESSAGE"

# ── Colours ────────────────────────────────────────────────────────────────────
_setup_colours() {
    if [ -t 1 ]; then
        BOLD='\033[1m' GREEN='\033[0;32m' CYAN='\033[0;36m'
        YELLOW='\033[0;33m' RED='\033[0;31m' DIM='\033[2m' RESET='\033[0m'
    else
        BOLD='' GREEN='' CYAN='' YELLOW='' RED='' DIM='' RESET=''
    fi
}

# ── Logging helpers ───────────────────────────────────────────────────────────
step() { printf "\n${BOLD}==> %s${RESET}\n" "$1"; }
info() { printf "    ${CYAN}%-12s${RESET} %s\n" "$1" "$2"; }
warn() { printf "    ${YELLOW}warn:${RESET} %s\n" "$1" >&2; }
err() {
    printf "\n    ${RED}error:${RESET} %s\n\n" "$1" >&2
    exit 1
}

_record_ok() {
    RESULTS+=("ok:$1:$2")
    printf "  ${GREEN}✓${RESET}  %-10s %s\n" "$1" "$2"
}
_record_skip() {
    RESULTS+=("skip:$1:$2")
    printf "  ${DIM}○  %-10s %s${RESET}\n" "$1" "$2"
}
_record_fail() {
    RESULTS+=("fail:$1:$2")
    printf "  ${RED}✗  %-10s %s${RESET}\n" "$1" "$2"
}

# ── Helpers ───────────────────────────────────────────────────────────────────
_require_cmd() { command -v "$1" >/dev/null 2>&1 || err "required command not found: $1"; }
_has_cmd() { command -v "$1" >/dev/null 2>&1; }

# Resolve an artifact directory exactly as Cargo does. The shared resolver may
# print a repository-relative path (the default `target/...`) or an absolute
# path (`CARGO_TARGET_DIR` outside the checkout); package assembly needs an
# absolute path in both cases because it changes directories while staging.
_cargo_output_dir() {
    local output
    output="$("${REPO_DIR}/scripts/cargo-output-dir.py" "$@")"
    if [[ "${output}" = /* ]]; then
        printf '%s\n' "${output}"
    else
        printf '%s\n' "${REPO_DIR}/${output}"
    fi
}

# Clean up directories that may contain root-owned files from Docker
_docker_rm() {
    local dir="$1"
    rm -rf "${dir}" 2>/dev/null ||
        docker run --rm -v "${dir}:/cleanup" alpine rm -rf /cleanup 2>/dev/null ||
        true
}

_should_build() {
    local fmt="$1"
    [[ -z "${ONLY}" ]] || [[ ",${ONLY}," == *",${fmt},"* ]]
}

# ── Argument parsing ──────────────────────────────────────────────────────────
_parse_args() {
    while [[ $# -gt 0 ]]; do
        case "$1" in
        --version)
            VERSION="$2"
            shift 2
            ;;
        --arch)
            TARGET_ARCH="$2"
            shift 2
            ;;
        --skip-build)
            SKIP_BUILD=true
            shift
            ;;
        --only)
            ONLY="$2"
            shift 2
            ;;
        -h | --help)
            _usage
            exit 0
            ;;
        *) err "unknown option: $1" ;;
        esac
    done
}

_usage() {
    # Print the block comment at the top of this script
    sed -n '2,/^[^#]/{ /^#/!d; s/^# \{0,1\}//; p }' "${BASH_SOURCE[0]}"
}

# Resolve VERSION from workspace Cargo.toml [workspace.package] version field
_resolve_version() {
    if [[ -z "${VERSION}" ]]; then
        VERSION="$(grep -A5 '^\[workspace\.package\]' "${REPO_DIR}/Cargo.toml" |
            grep '^version' |
            head -1 |
            sed -E 's/version *= *"([^"]+)".*/\1/')"
        VERSION="${VERSION:-0.1.0}"
    fi
}

# ── Step 1: Build binary tarball ──────────────────────────────────────────────
PLATFORM=""
TARBALL_NAME=""
TARBALL_PATH=""
DEBUG_TARBALL_NAME=""
DEBUG_TARBALL_PATH=""

_init_tarball_vars() {
    PLATFORM="linux-${TARGET_ARCH}"
    TARBALL_NAME="hew-v${VERSION}-${PLATFORM}.tar.gz"
    TARBALL_PATH="${DIST_DIR}/${TARBALL_NAME}"
    # The compiler's split debug info, `.build-id/xx/yyyy.debug` under one
    # top-level directory; the -dbgsym and -debuginfo packages install it.
    DEBUG_TARBALL_NAME="hew-v${VERSION}-${PLATFORM}-debug.tar.gz"
    DEBUG_TARBALL_PATH="${DIST_DIR}/${DEBUG_TARBALL_NAME}"
}

build_tarball() {
    _init_tarball_vars

    if $SKIP_BUILD; then
        if [[ -f "${TARBALL_PATH}" ]]; then
            _record_ok "tarball" "${TARBALL_PATH} (existing)"
        else
            warn "tarball not found at ${TARBALL_PATH}; package builds that need it will fail"
            _record_skip "tarball" "skipped (--skip-build, tarball absent)"
        fi
        return 0
    fi

    step "Building from source"
    cd "${REPO_DIR}"

    info "make" "release compiler and target libraries..."
    make release

    local release_dir
    release_dir="$(_cargo_output_dir --native --profile release)"

    step "Assembling tarball"
    local staging_root="${DIST_DIR}/.staging-$$"
    local staging="${staging_root}/hew-v${VERSION}-${PLATFORM}"
    rm -rf "${staging_root}"
    mkdir -p "${staging}/bin" "${staging}/lib" "${staging}/std" "${staging}/include" "${staging}/completions"

    if [[ -f "${release_dir}/hew" ]]; then
        cp "${release_dir}/hew" "${staging}/bin/"
        chmod +x "${staging}/bin/hew"
    else
        warn "binary not found: ${release_dir}/hew"
    fi
    install -m755 "${release_dir}/hew-live-host" "${staging}/bin/"

    # `make release` owns the complete library product: the flat native
    # fallback, target-specific native archives, and portable WASI archives.
    cp -LR "${REPO_DIR}/build/lib/." "${staging}/lib/"

    # Standard library sources (all .hew files, including subdirectories)
    cp -r "${REPO_DIR}/std/." "${staging}/std/"
    mkdir -p "${staging}/share/hew"
    # Every debugger helper: gdb and lldb scripts, the init files and the natvis.
    for helper in "${REPO_DIR}"/scripts/debug/*; do
        [[ -f "${helper}" ]] || continue
        cp "${helper}" "${staging}/share/hew/"
    done
    cp "${REPO_DIR}/runtime/hew-cabi/include/hew.h" "${REPO_DIR}/runtime/hew-cabi/include/hew_host.h" "${staging}/include/"

    # Generate shell completions from built binaries
    for shell in bash zsh fish; do
        "${staging}/bin/hew" completions "${shell}" >"${staging}/completions/hew.${shell}"
    done

    cp "${REPO_DIR}/LICENSE-MIT" "${REPO_DIR}/LICENSE-APACHE" \
        "${REPO_DIR}/NOTICE" "${REPO_DIR}/THIRD-PARTY-LICENSES" "${REPO_DIR}/README.md" "${staging}/"

    sh "${REPO_DIR}/scripts/split-debug-symbols.sh" --triple "${TARGET_ARCH}-unknown-linux-gnu" \
        --built-dir "${release_dir}" --binary "${staging}/bin/hew" \
        --destination "${staging_root}/hew-v${VERSION}-${PLATFORM}-debug"

    mkdir -p "${DIST_DIR}"
    tar -czf "${TARBALL_PATH}" -C "${staging_root}" "hew-v${VERSION}-${PLATFORM}"
    tar -czf "${DEBUG_TARBALL_PATH}" -C "${staging_root}" "hew-v${VERSION}-${PLATFORM}-debug"
    rm -rf "${staging_root}"

    _record_ok "tarball" "${TARBALL_PATH}"
}

# ── Step 2: Build .deb ────────────────────────────────────────────────────────
build_debian() {
    _should_build "debian" || {
        _record_skip "debian" "not selected"
        return 0
    }
    _init_tarball_vars
    [[ -f "${TARBALL_PATH}" ]] || {
        _record_fail "debian" "tarball not found: ${TARBALL_PATH}"
        return 0
    }
    _has_cmd docker || {
        _record_skip "debian" "docker not available"
        return 0
    }

    step "Building .deb package"

    local deb_arch
    case "${TARGET_ARCH}" in
    x86_64) deb_arch="amd64" ;;
    aarch64) deb_arch="arm64" ;;
    *)
        _record_fail "debian" "unsupported arch: ${TARGET_ARCH}"
        return 0
        ;;
    esac

    local ctx="${DIST_DIR}/.deb-build-$$"
    _docker_rm "${ctx}"
    mkdir -p "${ctx}/hew-${VERSION}/debian/source"

    # Copy debian packaging files and patch version
    cp "${SCRIPT_DIR}/debian/control" \
        "${SCRIPT_DIR}/debian/copyright" \
        "${SCRIPT_DIR}/debian/changelog" \
        "${SCRIPT_DIR}/debian/hew-version" \
        "${SCRIPT_DIR}/debian/rules" \
        "${ctx}/hew-${VERSION}/debian/"
    [[ -f "${SCRIPT_DIR}/debian/source/format" ]] &&
        cp "${SCRIPT_DIR}/debian/source/format" "${ctx}/hew-${VERSION}/debian/source/"
    chmod +x "${ctx}/hew-${VERSION}/debian/rules"
    echo "${VERSION}" >"${ctx}/hew-${VERSION}/debian/hew-version"
    sed -i "s/@HEW_VERSION@/${VERSION}/g" "${ctx}/hew-${VERSION}/debian/control"
    sed -i "1s/^hew ([^)]*)/hew (${VERSION}-1)/" "${ctx}/hew-${VERSION}/debian/changelog"

    # Pre-place the tarballs so debian/rules skips the download
    cp "${TARBALL_PATH}" "${ctx}/hew-${VERSION}/"
    if [[ -f "${DEBUG_TARBALL_PATH}" ]]; then
        cp "${DEBUG_TARBALL_PATH}" "${ctx}/hew-${VERSION}/"
    fi

    info "docker" "debian:bookworm -> hew_${VERSION}-1_${deb_arch}.deb"
    if docker run --rm \
        -v "${ctx}:/build" \
        -w "/build/hew-${VERSION}" \
        debian:bookworm bash -c \
        'apt-get update -qq >/dev/null 2>&1 &&
             apt-get install -y -qq dpkg-dev debhelper curl >/dev/null 2>&1 &&
             dpkg-buildpackage -b -nc -us -uc 2>&1'; then
        local deb_name="hew_${VERSION}-1_${deb_arch}.deb"
        local dbgsym_name="hew-dbgsym_${VERSION}-1_${deb_arch}.deb"
        local runtime_name="libhew${VERSION}_${VERSION}-1_${deb_arch}.deb"
        if [[ -f "${ctx}/${deb_name}" && -f "${ctx}/${dbgsym_name}" && -f "${ctx}/${runtime_name}" ]]; then
            cp "${ctx}/${deb_name}" "${ctx}/${dbgsym_name}" "${ctx}/${runtime_name}" "${DIST_DIR}/"
            _docker_rm "${ctx}"
            _record_ok "debian" "${DIST_DIR}/${deb_name} ${DIST_DIR}/${dbgsym_name} ${DIST_DIR}/${runtime_name}"
        else
            _docker_rm "${ctx}"
            _record_fail "debian" ".deb not found after build"
        fi
    else
        _docker_rm "${ctx}"
        _record_fail "debian" "dpkg-buildpackage failed"
    fi
}

# ── Step 3: Build .rpm ────────────────────────────────────────────────────────
build_rpm() {
    _should_build "rpm" || {
        _record_skip "rpm" "not selected"
        return 0
    }
    _init_tarball_vars
    [[ -f "${TARBALL_PATH}" ]] || {
        _record_fail "rpm" "tarball not found: ${TARBALL_PATH}"
        return 0
    }
    _has_cmd docker || {
        _record_skip "rpm" "docker not available"
        return 0
    }

    step "Building .rpm package"

    local ctx="${DIST_DIR}/.rpm-build-$$"
    _docker_rm "${ctx}"
    mkdir -p "${ctx}"

    cp "${TARBALL_PATH}" "${ctx}/"
    [[ -f "${DEBUG_TARBALL_PATH}" ]] || {
        _record_fail "rpm" "debug symbols tarball not found: ${DEBUG_TARBALL_PATH}"
        return 0
    }
    cp "${DEBUG_TARBALL_PATH}" "${ctx}/"
    cp "${SCRIPT_DIR}/rpm/hew.spec" "${ctx}/"
    sed -i "s/^Version:.*/Version:        ${VERSION}/" "${ctx}/hew.spec"

    info "docker" "fedora:41 -> hew-${VERSION}-1.*.${TARGET_ARCH}.rpm"
    if docker run --rm \
        -v "${ctx}:/build" \
        fedora:41 bash -c \
        'dnf install -y rpm-build >/dev/null 2>&1 &&
             mkdir -p /root/rpmbuild/{SOURCES,SPECS,RPMS} &&
             cp /build/'"${TARBALL_NAME}"' /build/'"${DEBUG_TARBALL_NAME}"' /root/rpmbuild/SOURCES/ &&
             cp /build/hew.spec /root/rpmbuild/SPECS/ &&
             rpmbuild -bb /root/rpmbuild/SPECS/hew.spec 2>&1 &&
             cp /root/rpmbuild/RPMS/'"${TARGET_ARCH}"'/*.rpm /build/ 2>/dev/null'; then
        # RPM filename includes dist tag (e.g. .fc41), so glob for it
        local rpm_file debuginfo_file runtime_file
        rpm_file="$(ls "${ctx}"/hew-"${VERSION}"-1.*.rpm 2>/dev/null | head -1)"
        debuginfo_file="$(ls "${ctx}"/hew-debuginfo-"${VERSION}"-1.*.rpm 2>/dev/null | head -1)"
        runtime_file="$(ls "${ctx}"/libhew"${VERSION}"-"${VERSION}"-1.*.rpm 2>/dev/null | head -1)"
        if [[ -n "${rpm_file}" && -f "${rpm_file}" && -n "${debuginfo_file}" && -n "${runtime_file}" ]]; then
            cp "${rpm_file}" "${debuginfo_file}" "${runtime_file}" "${DIST_DIR}/"
            _docker_rm "${ctx}"
            _record_ok "rpm" "${DIST_DIR}/$(basename "${rpm_file}") ${DIST_DIR}/$(basename "${debuginfo_file}") ${DIST_DIR}/$(basename "${runtime_file}")"
        else
            _docker_rm "${ctx}"
            _record_fail "rpm" ".rpm not found after build"
        fi
    else
        _docker_rm "${ctx}"
        _record_fail "rpm" "rpmbuild failed"
    fi
}

# ── Step 4: Build .pkg.tar.zst (Arch Linux) ──────────────────────────────────
build_arch() {
    _should_build "arch" || {
        _record_skip "arch" "not selected"
        return 0
    }
    _init_tarball_vars
    [[ -f "${TARBALL_PATH}" ]] || {
        _record_fail "arch" "tarball not found: ${TARBALL_PATH}"
        return 0
    }
    _has_cmd docker || {
        _record_skip "arch" "docker not available"
        return 0
    }

    step "Building Arch Linux package"

    local ctx="${DIST_DIR}/.arch-build-$$"
    _docker_rm "${ctx}"
    mkdir -p "${ctx}"

    cp "${SCRIPT_DIR}/arch/PKGBUILD" "${ctx}/"
    sed -i "s/^pkgver=.*/pkgver=${VERSION}/" "${ctx}/PKGBUILD"
    # Place tarball where makepkg expects it (same dir as PKGBUILD)
    cp "${TARBALL_PATH}" "${ctx}/"

    info "docker" "archlinux:latest -> hew-bin-${VERSION}-1-${TARGET_ARCH}.pkg.tar.zst"
    if docker run --rm \
        -v "${ctx}:/build" \
        archlinux:latest bash -c \
        'pacman -Syu --noconfirm base-devel >/dev/null 2>&1 &&
             useradd -m builder &&
             cp -r /build /home/builder/pkg &&
             chown -R builder:builder /home/builder/pkg &&
             cd /home/builder/pkg &&
             su builder -c "makepkg -s --noconfirm --skipchecksums --skippgpcheck 2>&1" &&
             cp /home/builder/pkg/*.pkg.tar.zst /build/'; then
        local pkg_file
        pkg_file="$(ls "${ctx}"/hew-bin-*.pkg.tar.zst 2>/dev/null | head -1)"
        if [[ -n "${pkg_file}" && -f "${pkg_file}" ]]; then
            cp "${pkg_file}" "${DIST_DIR}/"
            _docker_rm "${ctx}"
            _record_ok "arch" "${DIST_DIR}/$(basename "${pkg_file}")"
        else
            _docker_rm "${ctx}"
            _record_fail "arch" ".pkg.tar.zst not found after build"
        fi
    else
        _docker_rm "${ctx}"
        _record_fail "arch" "makepkg failed"
    fi
}

# ── Step 5: Build .apk (Alpine Linux) ────────────────────────────────────────
build_alpine() {
    _should_build "alpine" || {
        _record_skip "alpine" "not selected"
        return 0
    }
    _has_cmd docker || {
        _record_skip "alpine" "docker not available"
        return 0
    }

    step "Building Alpine .apk package (musl-native)"

    # ── Build Alpine-specific musl tarball ────────────────────────────────────
    # Alpine needs musl-linked binaries (not glibc).  The Rust binaries are
    # built with --target x86_64-unknown-linux-musl.  MLIR/LLVM codegen is
    # embedded in the hew binary via static linking.

    _init_tarball_vars
    local alpine_platform="linux-musl-${TARGET_ARCH}"
    local alpine_tarball_name="hew-v${VERSION}-${alpine_platform}.tar.gz"
    local alpine_tarball="${DIST_DIR}/${alpine_tarball_name}"

    if $SKIP_BUILD && [[ -f "${alpine_tarball}" ]]; then
        info "alpine" "Using existing Alpine tarball: ${alpine_tarball}"
    elif $SKIP_BUILD && [[ -f "${TARBALL_PATH}" ]]; then
        # Fall back to the standard tarball (may fail on Alpine — glibc)
        warn "No musl tarball found; falling back to glibc tarball (may not work on Alpine)"
        alpine_tarball="${TARBALL_PATH}"
        alpine_tarball_name="${TARBALL_NAME}"
    elif $SKIP_BUILD; then
        _record_fail "alpine" "no tarball found: ${alpine_tarball} or ${TARBALL_PATH}"
        return 0
    else
        info "alpine" "Building musl-native binaries..."

        # Verify LLVM is available for llvm-sys / hew-codegen.
        if [[ -z "${LLVM_PREFIX:-}" ]]; then
            die "LLVM_PREFIX is not set — hew-codegen requires the LLVM series in llvm-version.env. Set LLVM_PREFIX to your LLVM installation."
        fi

        # Build Rust binaries with musl target
        local musl_target="x86_64-unknown-linux-musl"
        if [[ "${TARGET_ARCH}" == "aarch64" ]]; then
            musl_target="aarch64-unknown-linux-musl"
        fi

        info "cargo" "Building Rust binaries for ${musl_target}..."
        (cd "${REPO_DIR}" &&
            cargo build --release --target "${musl_target}" \
                -p hew-cli)
        info "cargo" "Building hew-native (release-lib) for ${musl_target}..."
        (cd "${REPO_DIR}" &&
            cargo build --profile release-lib --target "${musl_target}" -p hew-native)

        make -C "${REPO_DIR}" stage-portable-release-libs

        # Assemble Alpine tarball
        local staging_root="${DIST_DIR}/.alpine-staging-$$"
        local staging="${staging_root}/hew-v${VERSION}-${alpine_platform}"
        rm -rf "${staging_root}"
        mkdir -p "${staging}/bin" "${staging}/lib" "${staging}/std" "${staging}/include" "${staging}/completions"

        local musl_release
        local musl_release_lib
        musl_release="$(
            _cargo_output_dir --native --profile release --target "${musl_target}"
        )"
        musl_release_lib="$(
            _cargo_output_dir --native --profile release-lib --target "${musl_target}"
        )"
        if [[ -f "${musl_release}/hew" ]]; then
            cp "${musl_release}/hew" "${staging}/bin/"
            chmod +x "${staging}/bin/hew"
        else
            warn "musl binary not found: ${musl_release}/hew"
        fi

        if [[ -f "${musl_release_lib}/libhew_native.a" ]]; then
            cp "${musl_release_lib}/libhew_native.a" "${staging}/lib/libhew.a"
        else
            warn "musl runtime archive not found: ${musl_release_lib}/libhew_native.a"
        fi

        cp -R "${REPO_DIR}/build/portable-release-libs/wasm32-wasip1" "${staging}/lib/"

        # Standard library sources (all .hew files, including subdirectories)
        cp -r "${REPO_DIR}/std/." "${staging}/std/"
        cp "${REPO_DIR}/runtime/hew-cabi/include/hew.h" "${REPO_DIR}/runtime/hew-cabi/include/hew_host.h" "${staging}/include/"

        # Generate shell completions from built binaries
        for shell in bash zsh fish; do
            "${staging}/bin/hew" completions "${shell}" >"${staging}/completions/hew.${shell}"
        done

        cp "${REPO_DIR}/LICENSE-MIT" "${REPO_DIR}/LICENSE-APACHE" \
            "${REPO_DIR}/NOTICE" "${REPO_DIR}/THIRD-PARTY-LICENSES" "${REPO_DIR}/README.md" "${staging}/"

        tar -czf "${alpine_tarball}" -C "${staging_root}" "hew-v${VERSION}-${alpine_platform}"
        rm -rf "${staging_root}"
        info "alpine" "Alpine tarball: ${alpine_tarball}"
    fi

    # ── Build .apk from tarball ───────────────────────────────────────────────
    local ctx="${DIST_DIR}/.alpine-build-$$"
    _docker_rm "${ctx}"
    mkdir -p "${ctx}"

    # Patch APKBUILD to use the musl tarball name
    cp "${SCRIPT_DIR}/alpine/APKBUILD" "${ctx}/"
    sed -i "s/^pkgver=.*/pkgver=${VERSION}/" "${ctx}/APKBUILD"

    # Update the source URL/filename to match our Alpine tarball
    if [[ "${alpine_tarball_name}" == *"musl"* ]]; then
        sed -i 's|linux-${_hew_arch}|linux-musl-${_hew_arch}|g' "${ctx}/APKBUILD"
    fi

    cp "${alpine_tarball}" "${ctx}/"

    local sha512
    sha512="$(sha512sum "${alpine_tarball}" | awk '{print $1}')"
    local apk_tarball_name
    apk_tarball_name="$(basename "${alpine_tarball}")"
    sed -i "s|^sha512sums=.*|sha512sums=\"${sha512}  ${apk_tarball_name}\"|" "${ctx}/APKBUILD"

    info "docker" "alpine:3.21 -> hew-${VERSION}.apk"
    if docker run --rm \
        -v "${ctx}:/build" \
        alpine:3.21 sh -c '
            apk update >/dev/null 2>&1 &&
            apk add --no-cache alpine-sdk sudo >/dev/null 2>&1 &&
            adduser -D builder &&
            addgroup builder abuild &&
            echo "builder ALL=(ALL) NOPASSWD: ALL" >> /etc/sudoers &&
            mkdir -p /home/builder/pkg &&
            cp /build/* /home/builder/pkg/ &&
            chown -R builder:builder /home/builder/pkg &&
            su builder -c "abuild-keygen -a -n >/dev/null 2>&1" &&
            cp /home/builder/.abuild/*.rsa.pub /etc/apk/keys/ &&
            su builder -c "
                cd /home/builder/pkg &&
                SRCDEST=/home/builder/pkg abuild -r 2>&1
            " &&
            cp /home/builder/packages/*/'"${TARGET_ARCH}"'/*.apk /build/ 2>/dev/null ||
            cp /home/builder/packages/*/*.apk /build/ 2>/dev/null'; then
        local apk_file
        apk_file="$(ls "${ctx}"/hew-*.apk 2>/dev/null | head -1)"
        if [[ -n "${apk_file}" && -f "${apk_file}" ]]; then
            cp "${apk_file}" "${DIST_DIR}/"
            _docker_rm "${ctx}"
            _record_ok "alpine" "${DIST_DIR}/$(basename "${apk_file}")"
        else
            _docker_rm "${ctx}"
            _record_fail "alpine" ".apk not found after build"
        fi
    else
        _docker_rm "${ctx}"
        _record_fail "alpine" "abuild failed"
    fi
}

# ── Step 6: Build Docker image ────────────────────────────────────────────────
build_docker() {
    _should_build "docker" || {
        _record_skip "docker" "not selected"
        return 0
    }
    _init_tarball_vars
    [[ -f "${TARBALL_PATH}" ]] || {
        _record_fail "docker" "tarball not found: ${TARBALL_PATH}"
        return 0
    }
    _has_cmd docker || {
        _record_skip "docker" "docker not available"
        return 0
    }

    step "Building Docker image"

    local ctx="${DIST_DIR}/.docker-build-$$"
    _docker_rm "${ctx}"
    mkdir -p "${ctx}"

    if ! tar -xzf "${TARBALL_PATH}" -C "${ctx}" --strip-components=1; then
        _docker_rm "${ctx}"
        _record_fail "docker" "could not extract ${TARBALL_PATH}"
        return 0
    fi

    local tag="hew:local-${VERSION}"
    info "docker" "${tag}"
    if docker buildx build -f "${SCRIPT_DIR}/docker/Dockerfile.release" \
        --target runtime --build-context "tarball=${ctx}" \
        --build-arg "VERSION=${VERSION}" --load -t "${tag}" "${REPO_DIR}"; then
        _docker_rm "${ctx}"
        _record_ok "docker" "${tag}"
    else
        _docker_rm "${ctx}"
        _record_fail "docker" "docker build failed"
    fi
}

# ── Step 7: Syntax checks ────────────────────────────────────────────────────
check_shell() {
    _should_build "shell" || {
        _record_skip "shell" "not selected"
        return 0
    }

    step "Syntax-checking install.sh"
    if bash -n "${SCRIPT_DIR}/install.sh" 2>&1; then
        _record_ok "shell" "install.sh syntax OK"
    else
        _record_fail "shell" "install.sh has syntax errors"
    fi
}

check_ps1() {
    _should_build "ps1" || {
        _record_skip "ps1" "not selected"
        return 0
    }
    _has_cmd pwsh || {
        _record_skip "ps1" "pwsh not available"
        return 0
    }

    step "Syntax-checking install.ps1"
    if pwsh -NoProfile -Command \
        "[System.Management.Automation.Language.Parser]::ParseFile('${SCRIPT_DIR}/install.ps1', [ref]\$null, [ref]\$errors); if (\$errors.Count -gt 0) { \$errors | ForEach-Object { Write-Error \$_ }; exit 1 }" 2>&1; then
        _record_ok "ps1" "install.ps1 syntax OK"
    else
        _record_fail "ps1" "install.ps1 has syntax errors"
    fi
}

# ── Summary ───────────────────────────────────────────────────────────────────
print_summary() {
    local ok=0 skip=0 fail=0
    for r in "${RESULTS[@]}"; do
        case "${r%%:*}" in
        ok) ok=$((ok + 1)) ;;
        skip) skip=$((skip + 1)) ;;
        fail) fail=$((fail + 1)) ;;
        esac
    done

    printf "\n${BOLD}Summary${RESET}: ${GREEN}%d ok${RESET}, ${DIM}%d skipped${RESET}, ${RED}%d failed${RESET}\n\n" \
        "$ok" "$skip" "$fail"

    if ((fail > 0)); then
        return 1
    fi
}

# ── Main ──────────────────────────────────────────────────────────────────────
main() {
    _setup_colours
    _parse_args "$@"
    _resolve_version

    step "Hew v${VERSION} — ${TARGET_ARCH}"
    mkdir -p "${DIST_DIR}"

    build_tarball
    build_debian
    build_rpm
    build_arch
    build_alpine
    build_docker
    check_shell
    check_ps1

    print_summary
}

main "$@"
