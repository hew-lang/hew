"""Compare ordinary and coroutine stream waits on Linux.

Run with an optimized native Hew installation, for example
    python3 wait_cost.py --hew hew --tasks 1000 10000 --workers 1 2

Each JSON line describes a fresh process. RSS includes the task, gate, shared
reply channel and runtime. Compare slopes between scales. Reservation size is
virtual address space. The active workload times complete request/reply waves,
including the coordinator, excluding setup, the stdin barrier and task joins.
Compare --tasks 1 --rounds 10000 with and without --batch 10000 to measure
buffering the same work versus waiting for each reply. Process CPU time also
includes setup and joins.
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


def build(hew, directory, mode):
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
        [hew, "build", "--release", "--emit-llvm", fixture, "-o", program],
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


def sample(program, workers, tasks, rounds, batch=1):
    env = dict(os.environ, HEW_WORKERS=str(workers))
    ids = tasks * (tasks - 1) // 2
    before = resource.getrusage(resource.RUSAGE_CHILDREN)
    with subprocess.Popen(
        [program, str(tasks), str(rounds), str(batch)],
        env=env,
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        text=True,
    ) as child:
        try:
            if not select.select([child.stdout], [], [], 120)[0]:
                raise TimeoutError("participants did not reach the gate")
            ready = child.stdout.readline().split()
            if ready[:3] != ["ready", str(tasks), str(ids)]:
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
            output, _ = child.communicate("go\n", timeout=120)
        finally:
            if child.poll() is None:
                child.kill()
    after = resource.getrusage(resource.RUSAGE_CHILDREN)
    done = output.split()
    checksum = tasks * rounds * (rounds + 1) // 2
    expected = ["done", str(ids * (rounds + 1)), str(checksum)]
    if child.returncode or done[:3] != expected:
        raise RuntimeError(f"invalid replies: {done}, status {child.returncode}")
    return dict(
        mode=program.name,
        workers=workers,
        tasks=tasks,
        rounds=rounds,
        batch=batch,
        ready_ns=int(ready[3]),
        exchange_ns=int(done[3]),
        process_cpu_s=(after.ru_utime - before.ru_utime)
        + (after.ru_stime - before.ru_stime),
        rss_kib=fields["Rss"],
        virtual_kib=fields["VmSize"],
        threads=fields["Threads"],
        maps=maps,
    )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--hew", default="hew")
    parser.add_argument("--tasks", type=int, nargs="+", default=[1000, 10000])
    parser.add_argument("--workers", type=int, nargs="+", default=[1, 2])
    parser.add_argument("--rounds", type=int, default=10)
    parser.add_argument("--batch", type=int, default=1)
    parser.add_argument("--repeat", type=int, default=3)
    args = parser.parse_args()
    if min(*args.tasks, *args.workers, args.rounds, args.batch, args.repeat) < 1:
        parser.error("counts must be positive")
    if args.rounds % args.batch:
        parser.error("rounds must be divisible by batch size")
    if max(args.workers) > 256:
        parser.error("Hew supports up to 256 workers")
    with tempfile.TemporaryDirectory(prefix="wait-cost-") as tmp:
        programs = [build(args.hew, Path(tmp), m) for m in ("stack", "coroutine")]
        # The same 512 announcements without a receive must use much less
        # address space. Current Linux pooled stacks reserve 17 MiB per turn.
        idle = sample(programs[0], 1, 512, 0)
        parked = sample(programs[0], 1, 512, 1)
        extra = parked["virtual_kib"] - idle["virtual_kib"]
        print(
            f"512 waiting tasks reserved {extra} KiB more than the no-wait control",
            file=sys.stderr,
        )
        if extra < 512 * 8192:
            raise RuntimeError("gate did not retain the expected pooled stacks")
        for workers in args.workers:
            for tasks in args.tasks:
                for repetition in range(args.repeat):
                    order = reversed(programs) if repetition % 2 else programs
                    for program in order:
                        row = sample(program, workers, tasks, args.rounds, args.batch)
                        print(json.dumps(dict(row, repetition=repetition)), flush=True)


if __name__ == "__main__":
    main()
