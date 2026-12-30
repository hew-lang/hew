#!/usr/bin/env bash
# Install packages of LLVM ${LLVM_MAJOR} from apt.llvm.org, and make that
# Clang the `clang` on PATH when it is installed. lld comes with it: hew links
# with GNU ld when there is no `ld.lld`, which takes four times as long. Only
# the LLVM source is refreshed, so an unrelated source on the image cannot fail
# the step.
set -euo pipefail

: "${LLVM_MAJOR:?LLVM_MAJOR must be set}"
if [[ " $* " == *" clang-${LLVM_MAJOR} "* ]]; then
    set -- "$@" "lld-${LLVM_MAJOR}"
fi
here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
list=/etc/apt/sources.list.d/llvm.list

sudo mkdir -p /etc/apt/keyrings
"${here}/retry-download.sh" wget -qO /tmp/llvm-snapshot.gpg.key https://apt.llvm.org/llvm-snapshot.gpg.key
sudo cp /tmp/llvm-snapshot.gpg.key /etc/apt/keyrings/llvm.asc
echo "deb [signed-by=/etc/apt/keyrings/llvm.asc] http://apt.llvm.org/noble/ llvm-toolchain-noble-${LLVM_MAJOR} main" \
    | sudo tee "${list}" >/dev/null
sudo apt-get -o Acquire::Retries=3 update -qq \
    -o Dir::Etc::sourcelist="${list}" -o Dir::Etc::sourceparts=- -o APT::Get::List-Cleanup=0
# Recommends stay on: llvm-N recommends llvm-N-dev, whose headers llvm-sys
# needs. Ubuntu's own lists come from the image, refreshed once if a
# dependency's recorded download is gone.
apt=(sudo apt-get -o Acquire::Retries=1 -o DPkg::Lock::Timeout=30)
if ! "${apt[@]}" install -y -qq "$@"; then
    "${apt[@]}" update -qq || echo "::warning::apt-get update failed for some sources"
    "${apt[@]}" install -y -qq "$@"
fi
if [[ -x "/usr/bin/clang-${LLVM_MAJOR}" ]]; then
    sudo update-alternatives --install /usr/bin/clang clang "/usr/bin/clang-${LLVM_MAJOR}" 100
    sudo update-alternatives --install /usr/bin/ld.lld ld.lld "/usr/bin/ld.lld-${LLVM_MAJOR}" 100
    ld.lld --version
fi
