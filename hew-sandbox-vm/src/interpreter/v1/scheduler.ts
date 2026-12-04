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
  private readonly timers: Array<{ at: number; wake(): void }> = [];
  private deadline: { at: number; arrived(): void } | null = null;
  private readonly random: SeededPrng;
  private readonly replaySteps: Array<{ id: string; ticket: number }>;
  private nextTicket = 0;
  private replayIndex = 0;
  private readonly pendingHostOperations = new Set<Promise<void>>();
  private hostReady: (() => void) | undefined;

  /// A host operation retains its borrowed inputs until its completion is queued.
  /// Promise callbacks only enqueue work; frame execution stays in this scheduler.
  submitHost<T>(
    id: string,
    operation: Promise<T>,
    completed: (result: T) => void,
    failed: (error: unknown) => void,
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
    this.pendingHostOperations.add(completion);
  }

  /// A terminal VM failure cannot execute more source instructions. Producers
  /// still drain before their continuations and borrowed frame references retire.
  async retireHost(): Promise<void> {
    await Promise.all(this.pendingHostOperations);
    this.ready.length = 0;
    this.timers.length = 0;
  }

  constructor(
    private readonly trace: TraceBuilder,
    private readonly policy: "round_robin" | "chaos",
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

  after(nanos: bigint, wake: () => void): () => void {
    return this.at(
      this.trace.virtualTimeMs + Math.max(0, Number(nanos) / 1_000_000),
      wake,
    );
  }

  at(instant: number, wake: () => void): () => void {
    const timer = { at: instant, wake };
    this.timers.push(timer);
    return () => {
      const index = this.timers.indexOf(timer);
      if (index >= 0) this.timers.splice(index, 1);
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

  /// Whether `id` waits for its turn to run rather than for a wake.
  isReady(id: string): boolean {
    return this.ready.some((frame) => frame.id === id);
  }

  advanceSlice(): void {
    this.trace.advanceVirtualClock(
      this.trace.replay.virtual_clock.tick_ms,
      null,
    );
    this.fireTimers();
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
    for (let index = 0; index < this.timers.length; ) {
      if (this.timers[index]!.at <= this.trace.virtualTimeMs) {
        this.timers.splice(index, 1)[0]!.wake();
      } else {
        index += 1;
      }
    }
  }

  /// Run frames until `pending` reports nothing left to wait for, or until
  /// it still does and nothing can wake a frame. `pending` is consulted only
  /// when no frame is ready, so it never preempts a runnable turn, and a
  /// finished wait ends without moving the clock to a later timer. The timers
  /// due at an instant fire before a deadline at that instant.
  async run(
    pending: () => boolean,
    stepwise = false,
  ): Promise<"done" | "stalled"> {
    for (;;) {
      this.fireDeadline();
      // A `#[background]` actor's turns may never drain the ready queue, so a
      // program that declares one rechecks between steps.
      if (stepwise && !pending()) return "done";
      if (this.ready.length === 0) {
        if (!pending()) return "done";
        const instants = this.timers.map((timer) => timer.at);
        if (this.deadline) instants.push(this.deadline.at);
        if (instants.length > 0) {
          const next = Math.min(...instants);
          this.trace.advanceVirtualClock(next - this.trace.virtualTimeMs, null);
          this.fireTimers();
        } else if (this.pendingHostOperations.size > 0) {
          await new Promise<void>((resolve) => {
            this.hostReady = resolve;
          });
        } else {
          return "stalled";
        }
        continue;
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
