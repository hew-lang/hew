#!/usr/bin/env bash
# Use the hosted image's package lists first. Refresh once when a package is
# missing from the lists or its recorded download is no longer available.
# A third-party source on the image (packages.microsoft.com has answered 403)
# can fail the refresh without affecting the packages asked for, so a failed
# refresh only warns; the install that follows decides.
set -euo pipefail

apt=(sudo apt-get -o Acquire::Retries=1 -o DPkg::Lock::Timeout=30
    -o Acquire::http::Timeout=15 -o Acquire::https::Timeout=15)
install=("${apt[@]}" install -y --no-upgrade --no-install-recommends "$@")
if ! "${install[@]}"; then
    "${apt[@]}" update || echo "::warning::apt-get update failed for some sources"
    "${install[@]}"
fi
