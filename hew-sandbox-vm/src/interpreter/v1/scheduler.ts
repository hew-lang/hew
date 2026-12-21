import type { TraceBuilder } from "../trace.js";
import { SeededPrng } from "../../scheduler/prng.js";

interface ReadyFrame {
  id: string;
  ticket: number;
  resume(): void;
}

/// The VM runs a frame until it returns or parks on a SIR suspension. A wake
/// queues that same frame; no actor turn recursively runs another actor.
export class FrameScheduler {
  private readonly ready: ReadyFrame[] = [];
  private readonly settling: Array<() => void> = [];
  private readonly timers = new Set<{
    at: number;
    wake(): void;
    cancelled: boolean;
  }>();
  private deadline: { at: number; arrived(): void } | null = null;
  private readonly random: SeededPrng;
  private readonly replaySteps: Array<{ id: string; ticket: number }>;
  private nextTicket = 0;
  private replayIndex = 0;
  /// A frame has run since the clock last moved.
  private ranSinceClock = false;
  private readonly pendingHostOperations = new Map<
    Promise<void>,
    number | undefined
  >();
  private hostReady: (() => void) | undefined;

  /// A host operation retains its borrowed inputs until its completion is queued.
  /// Promise callbacks only enqueue work; frame execution stays in this scheduler.
  submitHost<T>(
    id: string,
    operation: Promise<T>,
    completed: (result: T) => void,
    failed: (error: unknown) => void,
    readerDeadline?: number,
  ): void {
    let completion: Promise<void>;
    const deliver = (resume: () => void): void => {
      this.pendingHostOperations.delete(completion);
      this.enqueue(id, resume);
      this.hostReady?.();
      this.hostReady = undefined;
    };
    completion = operation.then(
      (result) => deliver(() => completed(result)),
      (error: unknown) => deliver(() => failed(error)),
    );
    this.pendingHostOperations.set(completion, readerDeadline);
  }

  /// A terminal VM failure cannot execute more source instructions. Producers
  /// still drain before their continuations and borrowed frame references retire.
  async retireHost(): Promise<void> {
    await Promise.all(this.pendingHostOperations.keys());
    this.ready.length = 0;
    this.settling.length = 0;
    this.timers.clear();
  }

  constructor(
    private readonly trace: TraceBuilder,
    private readonly policy: "round_robin" | "chaos",
    /// Whether the frame queued under `id` is a `#[background]` actor's turn.
    private readonly isBackground: (id: string) => boolean = () => false,
    private remainingPicks?: number,
    private readonly frozenClock = false,
  ) {
    this.random = new SeededPrng(trace.replay.seed);
    this.replaySteps = trace.replay.inputs.flatMap((input) => {
      const data = input.data;
      return input.kind === "user_event" &&
        data !== null &&
        typeof data === "object" &&
        !Array.isArray(data) &&
        data.family === "actor.scheduler-step" &&
        typeof data.actor_id === "string" &&
        typeof data.ready_id === "number"
        ? [{ id: data.actor_id, ticket: data.ready_id }]
        : [];
    });
  }

  enqueue(id: string, resume: () => void): void {
    this.ready.push({ id, ticket: ++this.nextTicket, resume });
  }

  /// A synchronous testing.settle call resumes after ready work drains.
  /// Nested calls resume innermost first without selecting another frame or
  /// adding a replay ticket for the caller. Give background work one turn.
  afterReady(resume: () => void): void {
    this.settling.push(resume);
    this.ranSinceClock = false;
  }

  deadlineAfter(nanos: bigint): number {
    const now = this.trace.virtualTimeMs;
    if (nanos <= 0n) return now;
    const deadline = now + Number(nanos) / 1_000_000;
    // A large replay clock can round a positive delay back to the current
    // instant. A periodic callback must never rearm itself as already due.
    return deadline > now ? deadline : now + Math.abs(now) * Number.EPSILON;
  }

  after(nanos: bigint, wake: () => void): () => void {
    return this.at(this.deadlineAfter(nanos), wake);
  }

  at(instant: number, wake: () => void): () => void {
    const timer = { at: instant, wake, cancelled: false };
    this.timers.add(timer);
    return () => {
      timer.cancelled = true;
      this.timers.delete(timer);
    };
  }

  /// The program's one shutdown deadline. Unlike a timer it does not wait for
  /// the ready frames: it arrives before any of them once it is due.
  setDeadline(at: number, arrived: () => void): void {
    this.deadline = { at, arrived };
  }

  clearDeadline(): void {
    this.deadline = null;
  }

  /// Whether a frame that yields would let something else go first.
  hasRunnableWork(): boolean {
    return this.ready.length > 0 || this.deadlineDue();
  }

  runnableActors(actors: ReadonlyMap<string, { alive: boolean }>): number {
    const ready = new Set<string>();
    for (const { id } of this.ready) if (actors.get(id)?.alive) ready.add(id);
    return ready.size;
  }

  get queueDepth(): number {
    return this.ready.length;
  }

  /// Whether `id` waits for its turn to run rather than for a wake.
  isReady(id: string): boolean {
    return this.ready.some((frame) => frame.id === id);
  }

  /// Work that does not poll, counted in the units of a polling budget:
  /// each spent budget moves the clock one slice.
  private unpolledWork = 0;

  countWork(budget: number): void {
    this.unpolledWork += 1;
    if (this.unpolledWork < budget) return;
    this.unpolledWork = 0;
    this.advanceSlice();
  }

  advanceSlice(): void {
    if (!this.frozenClock) {
      this.trace.advanceVirtualClock(
        this.trace.replay.virtual_clock.tick_ms,
        null,
      );
    }
    this.fireTimers();
  }

  /// `#[background]` turns never hold the clock (HEW-SPEC-2026 §5.9.1): once
  /// only they are ready and a frame has run since the clock last moved, it
  /// moves on to the next timer as though nothing were ready.
  private idle(): boolean {
    return (
      this.ready.length === 0 ||
      (this.ranSinceClock &&
        this.ready.every((frame) => this.isBackground(frame.id)))
    );
  }

  private deadlineDue(): boolean {
    return (
      this.deadline !== null && this.deadline.at <= this.trace.virtualTimeMs
    );
  }

  private fireDeadline(): void {
    if (!this.deadlineDue()) return;
    const { arrived } = this.deadline!;
    this.deadline = null;
    arrived();
  }

  private fireTimers(): void {
    const now = this.trace.virtualTimeMs;
    for (;;) {
      // A compute slice can cross several deadlines. Stable sorting keeps
      // the registration order of ties, as in the native timer wheel.
      const due = [];
      for (const timer of this.timers) {
        if (timer.at <= now) {
          this.timers.delete(timer);
          due.push(timer);
        }
      }
      if (due.length === 0) return;
      due.sort((a, b) => a.at - b.at);
      for (const timer of due) if (!timer.cancelled) timer.wake();
    }
  }

  /// Run frames until `pending` reports nothing left to wait for, or until
  /// it still does and nothing can wake a frame. `pending` is consulted only
  /// when no frame of the program's own is ready, so it never preempts a
  /// runnable turn, and a finished wait ends without moving the clock to a
  /// later timer. The timers due at an instant fire before a deadline at that
  /// instant.
  async run(
    pending: () => boolean,
    stepwise = false,
  ): Promise<"done" | "stalled" | "budget"> {
    for (;;) {
      this.fireDeadline();
      if (this.settling.length > 0 && this.idle()) {
        // A due timer can make another frame ready. Never advance to a
        // future timer or wait on a host operation to finish this call.
        this.fireTimers();
        if (this.idle()) this.settling.pop()!();
        continue;
      }
      // A `#[background]` actor's turns may never drain the ready queue, so a
      // program that declares one rechecks between steps.
      if (stepwise && !pending()) return "done";
      if (this.idle()) {
        if (!pending()) return "done";
        // A generator can fire work due now, but a future timer cannot
        // get it unstuck. Keep the normal stall and cancellation path.
        let next = this.deadline?.at ?? Infinity;
        for (const timer of this.timers) next = Math.min(next, timer.at);
        const now = this.trace.virtualTimeMs;
        if (next <= now) {
          this.ranSinceClock = false;
          this.fireTimers();
          continue;
        }
        // Ordinary file calls can settle without moving virtual time. A
        // transport pull, however, can be waiting for its own timer. Drive
        // the clock through that deadline, then let the host publish a ready
        // chunk or the timeout before advancing to any later timer.
        let firstReader = Infinity;
        for (const deadline of this.pendingHostOperations.values()) {
          if (deadline !== undefined)
            firstReader = Math.min(firstReader, deadline);
        }
        const driveReader =
          !this.frozenClock && firstReader < Infinity && next <= firstReader;
        if (this.pendingHostOperations.size > 0 && !driveReader) {
          await new Promise<void>((resolve) => {
            this.hostReady = resolve;
          });
          continue;
        }
        if (next < Infinity && !this.frozenClock) {
          this.trace.advanceVirtualClock(Math.max(0, next - now), null);
          this.ranSinceClock = false;
          this.fireTimers();
          continue;
        }
        // Background turns alone may still answer what `pending` waits for.
        if (this.ready.length === 0) {
          return "stalled";
        }
      }
      // Native driver budgets count picks. Leave the next frame queued so
      // the held-open report describes it before any instruction executes.
      if (this.remainingPicks !== undefined) {
        if (this.remainingPicks === 0) return "budget";
        this.remainingPicks--;
      }
      const replaying = this.replaySteps.length > 0;
      let index =
        this.policy === "chaos" ? this.random.nextIndex(this.ready.length) : 0;
      if (replaying) {
        const step = this.replaySteps[this.replayIndex++];
        index = this.ready.findIndex(
          (frame) => frame.id === step?.id && frame.ticket === step?.ticket,
        );
        if (index < 0)
          throw new Error(
            `replay scheduler frame ${step?.id}/${step?.ticket} is not ready`,
          );
      }
      const frame = this.ready.splice(index, 1)[0]!;
      this.ranSinceClock = true;
      this.trace.stepCommitted("actor.scheduler-step", frame.id);
      this.trace.recordReplayInput(
        {
          kind: "user_event",
          data: {
            family: "actor.scheduler-step",
            actor_id: frame.id,
            ready_id: frame.ticket,
          },
        },
        !replaying,
      );
      frame.resume();
    }
  }
}
