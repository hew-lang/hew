# syntax=docker/dockerfile:1
# Hew development image: everything the local build and test suites need,
# installed by scripts/dev-setup.sh from the repository's pins
# (llvm-version.env, rust-toolchain.toml, tools/toolchain.env).
#
# Published as ghcr.io/hew-lang/hew-dev by .github/workflows/dev-image.yml.
# The source tree is not part of the image; mount a checkout:
#   docker run --rm -it -v "$PWD:/work" -w /work ghcr.io/hew-lang/hew-dev make all
#
# Build locally from the repository root:
#   docker build -f .devcontainer/Dockerfile -t hew-dev .

ARG BASE_IMAGE=ubuntu:24.04
FROM ${BASE_IMAGE}

ENV RUSTUP_HOME=/usr/local/rustup \
    CARGO_HOME=/usr/local/cargo \
    LLVM_PREFIX=/opt/llvm \
    LLVM_SYS_231_PREFIX=/opt/llvm \
    PATH=/opt/node/bin:/opt/llvm/bin:/usr/local/cargo/bin:/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin

COPY llvm-version.env rust-toolchain.toml /tmp/hew-dev/
COPY tools/toolchain.env /tmp/hew-dev/tools/
COPY scripts/dev-setup.sh scripts/llvm-files.sh /tmp/hew-dev/scripts/

# A mounted checkout belongs to another uid (GitHub Actions, editors), and git
# refuses to read it unless the directory is marked safe.
RUN bash /tmp/hew-dev/scripts/dev-setup.sh \
    && bash /tmp/hew-dev/scripts/dev-setup.sh --check >/dev/null \
    && git config --system --add safe.directory '*' \
    && chmod -R a+rwX "${RUSTUP_HOME}" "${CARGO_HOME}" \
    && rm -rf /tmp/hew-dev /var/lib/apt/lists/* /root/.cache

ARG REVISION=unknown
LABEL org.opencontainers.image.source="https://github.com/hew-lang/hew" \
      org.opencontainers.image.description="Hew development toolchain: LLVM, Rust, wasm-pack, Binaryen, wasmtime, nextest, Node.js" \
      org.opencontainers.image.licenses="MIT OR Apache-2.0" \
      org.opencontainers.image.revision="${REVISION}"
