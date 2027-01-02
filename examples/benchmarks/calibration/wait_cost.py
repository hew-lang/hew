"""Compare ordinary and coroutine stream waits on Linux.

Run with an optimized native Hew installation, for example
    python3 wait_cost.py --hew hew --tasks 1000 10000 --workers 1 2

Each JSON line describes a fresh process. RSS includes the task, gate, shared
reply channel and runtime. Compare slopes between scales. Reservation size is
virtual address space. The active workload times complete request/reply waves,
including the coordinator, excluding setup, the stdin barrier and task joins.
Compare --tasks 1 --rounds 10000 with and without --batch 10000 to measure
buffering the same work versus waiting for each reply. Process CPU time also
includes setup and joins. Its user and system components and the context
switch counts cover the same process lifetime. Phase timers describe the
coordinator's wall clock. Participants may start before the final fork or
reply while gates open.

Pass --reply-shards 1 100 with --tasks 10000 to spread the same replies and
total capacity over 100 senders. This reduces contention per gate while
keeping the task population fixed. --compare-hew runs a second installation
adjacent to each sample and reverses order on alternate repetitions.
For the complementary control, keep --tasks 4096 --reply-shards 16 and
--rounds 1 fixed. Repeat with --reply-capacity 16, 32 and 256 for one,
two and 16 slots per sender. Compare system CPU time and voluntary
switches alongside exchange time to identify frequent blocking.

To isolate sender contention, run with --count-wakes --rounds 1 --workers 1
--tasks 1024 2048 4096 --reply-capacity 16 --reply-shards 1 16. Repeat without
--reply-capacity to allow a full wave to queue. The optional Linux linker
probe counts write starts and delivered write notifications, including those
coalesced by the scheduler. Do not compare its times with uninstrumented runs.
"""

import argparse
import json
import os
from pathlib import Path
import resource
import select
import subprocess
import sys
import tempfile


def wake_probe(directory):
    here = Path(__file__).resolve().parent
    obj = directory / "wait_cost_wakes.o"
    subprocess.run(
        [
            "cc",
            "-std=c11",
            "-O2",
            "-I",
            here.parents[2] / "runtime/hew-cabi/include",
            "-c",
            here / "wait_cost_wakes.c",
            "-o",
            obj,
        ],
        check=True,
    )
    return ["--link-lib", obj, "--link-lib", "-Wl,--wrap=hew_stream_write_start_native"]


def build(hew, directory, mode, link=()):
    source = Path(__file__).with_suffix(".hew").read_text()
    if mode == "coroutine":
        # This untaken path makes exchange resumable. The measured path has
        # the same stream operations, ownership and task wrapper in both builds.
        source = source.replace(
            "// The runner inserts the coroutine control here.",
            "if id < 0 { let _ = ready.try_send(id); }",
        )
    program = directory / mode
    fixture = program.with_suffix(".hew")
    fixture.write_text(source)
    subprocess.run(
        [hew, "build", "--release", "--emit-llvm", *link, fixture, "-o", program],
        check=True,
    )
    ir = program.with_suffix(".ll").read_text()
    resume = "__hew_fn_exchange$resume" in ir
    # LLVM can inline exchange into the participant wrapper.
    parks = any(
        (
            "__hew_fn_exchange" in body.splitlines()[0]
            or "__hew_fn_participant" in body.splitlines()[0]
        )
        and "@hew_stackful_wait(" in body.split("\n}", 1)[0]
        for body in ir.split("\ndefine ")[1:]
    )
    if (resume, parks) != (mode == "coroutine", mode == "stack"):
        raise RuntimeError(f"unexpected {mode} lowering: {resume=}, {parks=}")
    return program


def sample(
    program, workers, tasks, rounds, batch=1, shards=1, capacity=None, count_wakes=False
):
    if capacity is None:
        capacity = tasks * batch
    env = dict(os.environ, HEW_WORKERS=str(workers))
    ids = tasks * (tasks - 1) // 2
    before = resource.getrusage(resource.RUSAGE_CHILDREN)
    with subprocess.Popen(
        [program, str(tasks), str(rounds), str(batch), str(shards), str(capacity)],
        env=env,
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE if count_wakes else None,
        text=True,
    ) as child:
        try:
            if not select.select([child.stdout], [], [], 120)[0]:
                raise TimeoutError("participants did not reach the gate")
            ready = child.stdout.readline().split()
            if len(ready) != 5 or ready[:3] != ["ready", str(tasks), str(ids)]:
                raise RuntimeError(f"invalid readiness: {ready}")
            # Leave every gate unsignalled while the scheduler settles.
            if select.select([child.stdout], [], [], 0.05)[0]:
                raise RuntimeError("unexpected output or exit before release")
            proc = Path("/proc") / str(child.pid)
            fields = {}
            for name in ("status", "smaps_rollup"):
                for line in (proc / name).read_text().splitlines():
                    key, _, value = line.partition(":")
                    if key in ("Rss", "VmSize", "Threads"):
                        fields[key] = int(value.split()[0])
            maps = len((proc / "maps").read_text().splitlines())
            output, probe = child.communicate("go\n", timeout=120)
        finally:
            if child.poll() is None:
                child.kill()
    after = resource.getrusage(resource.RUSAGE_CHILDREN)
    done = output.split()
    checksum = tasks * rounds * (rounds + 1) // 2
    expected = ["done", str(ids * (rounds + 1)), str(checksum)]
    if child.returncode or len(done) != 6 or done[:3] != expected:
        raise RuntimeError(f"invalid replies: {done}, status {child.returncode}")
    counters = {}
    if count_wakes:
        words = probe.split()
        # One announcement per participant and one release/reply per round.
        expected_writes = tasks * (1 + 2 * rounds)
        if (
            len(words) != 4
            or words[::2] != ["writes", "wakes"]
            or int(words[1]) != expected_writes
        ):
            raise RuntimeError(f"invalid writer counters: {probe}")
        counters.update(write_starts=int(words[1]), write_wakes=int(words[3]))
    user = after.ru_utime - before.ru_utime
    system = after.ru_stime - before.ru_stime
    return dict(
        **counters,
        mode=program.name,
        workers=workers,
        tasks=tasks,
        rounds=rounds,
        batch=batch,
        reply_shards=shards,
        reply_capacity=capacity,
        writers_per_sink=tasks // shards,
        spawn_ns=int(ready[4]),
        announce_ns=int(ready[3]) - int(ready[4]),
        ready_ns=int(ready[3]),
        release_ns=int(done[4]),
        reply_ns=int(done[3]) - int(done[4]),
        exchange_ns=int(done[3]),
        join_ns=int(done[5]),
        process_cpu_s=user + system,
        process_user_s=user,
        process_system_s=system,
        voluntary_switches=after.ru_nvcsw - before.ru_nvcsw,
        involuntary_switches=after.ru_nivcsw - before.ru_nivcsw,
        rss_kib=fields["Rss"],
        virtual_kib=fields["VmSize"],
        threads=fields["Threads"],
        maps=maps,
    )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--hew", default="hew")
    parser.add_argument("--compare-hew")
    parser.add_argument("--count-wakes", action="store_true")
    parser.add_argument("--reply-capacity", type=int)
    parser.add_argument("--reply-shards", type=int, nargs="+", default=[1])
    parser.add_argument("--tasks", type=int, nargs="+", default=[1000, 10000])
    parser.add_argument("--workers", type=int, nargs="+", default=[1, 2])
    parser.add_argument("--rounds", type=int, default=10)
    parser.add_argument("--batch", type=int, default=1)
    parser.add_argument("--repeat", type=int, default=3)
    args = parser.parse_args()
    if (
        min(
            *args.tasks,
            *args.workers,
            *args.reply_shards,
            args.rounds,
            args.batch,
            args.repeat,
        )
        < 1
    ):
        parser.error("counts must be positive")
    if any(tasks % shards for tasks in args.tasks for shards in args.reply_shards):
        parser.error("task count must be divisible by the number of reply channels")
    if args.reply_capacity is not None and (
        args.reply_capacity < 1
        or any(args.reply_capacity % n for n in args.reply_shards)
    ):
        parser.error(
            "total reply capacity must be positive and divisible by the number of channels"
        )
    if args.rounds % args.batch:
        parser.error("rounds must be divisible by batch size")
    if max(args.workers) > 256:
        parser.error("Hew supports up to 256 workers")
    with tempfile.TemporaryDirectory(prefix="wait-cost-") as tmp:
        link = wake_probe(Path(tmp)) if args.count_wakes else ()
        compilers = {"baseline": args.hew}
        if args.compare_hew:
            compilers["comparison"] = args.compare_hew
        programs = []
        for label in compilers:
            (Path(tmp) / label).mkdir()
        for mode in ("stack", "coroutine"):
            for label, hew in compilers.items():
                programs.append(build(hew, Path(tmp) / label, mode, link))
        # The same 512 announcements without a receive must use much less
        # address space. Current Linux pooled stacks reserve 17 MiB per turn.
        idle = sample(programs[0], 1, 512, 0, count_wakes=args.count_wakes)
        parked = sample(programs[0], 1, 512, 1, count_wakes=args.count_wakes)
        extra = parked["virtual_kib"] - idle["virtual_kib"]
        print(
            f"512 waiting tasks reserved {extra} KiB more than the no-wait control",
            file=sys.stderr,
        )
        if extra < 512 * 8192:
            raise RuntimeError("gate did not retain the expected pooled stacks")
        for workers in args.workers:
            for tasks in args.tasks:
                for shards in args.reply_shards:
                    for repetition in range(args.repeat):
                        order = reversed(programs) if repetition % 2 else programs
                        for program in order:
                            row = sample(
                                program,
                                workers,
                                tasks,
                                args.rounds,
                                args.batch,
                                shards,
                                args.reply_capacity,
                                args.count_wakes,
                            )
                            row.update(build=program.parent.name, repetition=repetition)
                            print(json.dumps(row), flush=True)


if __name__ == "__main__":
    main()
