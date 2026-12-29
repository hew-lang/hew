#!/usr/bin/env bash
# Run a command with a time limit. When it runs out, print what every process
# under the command is waiting for to stderr, then stop them and fail. Linux
# only. The command keeps its standard output.
#
# usage: explain-hang.sh SECONDS COMMAND [ARG...]
set -euo pipefail

limit=$1
shift
"$@" &
command=$!
if timeout "$limit" tail --pid="$command" -f /dev/null; then
    wait "$command"
    exit
fi

exec >&2
set +e

processes=()
collect() {
    local child
    processes+=("$1")
    for child in $(pgrep -P "$1"); do collect "$child"; done
}
collect "$command"

echo "::error::still running after ${limit}s: $*"
ps -o pid,ppid,stat,wchan:32,etime,time,args -p "$(IFS=,; echo "${processes[*]}")"
for pid in "${processes[@]}"; do
    echo "::group::Process $pid: $(tr '\0' ' ' < "/proc/$pid/cmdline")"
    sudo ls -l "/proc/$pid/fd"
    for thread in "/proc/$pid/task"/*; do
        echo "thread ${thread##*/} $(< "$thread/comm")"
        sudo cat "$thread/syscall" "$thread/stack"
    done
    echo "::endgroup::"
done

# The kernel's view above needs no download, so it is printed first.
command -v gdb > /dev/null || "$(dirname "$0")/install-ubuntu-packages.sh" gdb > /dev/null
for pid in "${processes[@]}"; do
    echo "::group::Stacks of process $pid"
    sudo timeout 60 gdb -p "$pid" -batch -nx -iex "set debuginfod enabled off" \
        -ex "thread apply all backtrace" 2>&1
    echo "::endgroup::"
done

kill -KILL "${processes[@]}"
exit 124
