#!/usr/bin/env bash
# Run the hew-runtime unit tests whose names contain any FILTER under Miri.
#
#   scripts/miri-tests.sh TOOLCHAIN JOBS FILTER...
#
# libtest would match every test in the crate against every filter inside the
# interpreter, which costs more than running the tests. This resolves the names
# once, outside it, and runs them by exact name. Each of the JOBS processes
# interprets one batch and needs about 1.5 GB.
set -euo pipefail

toolchain=$1
jobs=$2
shift 2

miri=(cargo "+$toolchain" miri test -q -p hew-runtime --no-default-features --lib --)

filters=()
for filter in "$@"; do
    filters+=(-e "$filter")
done
tests=$("${miri[@]}" --list | sed -n 's/: test$//p' | grep -F "${filters[@]}")
echo "miri: $(wc -l <<<"$tests") tests"
xargs -n 12 -P "$jobs" "${miri[@]}" --exact <<<"$tests"
