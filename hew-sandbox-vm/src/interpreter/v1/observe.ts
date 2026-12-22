import type { FrameScheduler } from "./scheduler.js";

// Observe the current execution only. Mailbox loss follows the incarnation,
// while terminal losses by type survive until the guest exits.
interface Mailbox {
  readonly alive: boolean;
  readonly identity: bigint;
  readonly layout: { id: number; name: string };
  readonly mailbox: readonly unknown[];
}

const losses = [
  "mailbox.dropped_new_total",
  "mailbox.dropped_old_total",
  "mailbox.coalesced_total",
  "mailbox.dropped_on_stop_total",
  "timer.refused_total",
  "timer.rejected_total",
] as const;
type Loss = (typeof losses)[number];
const terminal = "mailbox.dropped_on_stop_by_type_total";
const counters = [
  "actors.turns_total",
  "heap.allocated_total",
  "heap.freed_total",
  "collection.retains_total",
  "collection.detaches_total",
  "collection.copied_elements_total",
  "collection.copied_bytes_total",
  "collection.traversed_slots_total",
  "string.copied_bytes_total",
];
const gauges = [
  "observe.hot_enabled",
  "actors.live",
  "heap.live_bytes",
  "scheduler.queue_depth",
  "scheduler.runnable_actors",
  "mailbox.depth",
  "mailbox.depth_max",
  "mailbox.depth_p99",
];

export class RuntimeObservation {
  readonly hot: boolean;
  private turns = 0n;
  private retains = 0n;
  private detaches = 0n;
  private copiedElements = 0n;
  private copiedBytes = 0n;
  private traversedSlots = 0n;
  private stringBytes = 0n;
  private readonly counts = new WeakMap<Mailbox, Map<Loss, bigint>>();
  private readonly retired = new Map<Mailbox["layout"], bigint>();

  constructor(
    setting: string | undefined,
    private readonly scheduler: FrameScheduler,
    private readonly measure: () => {
      live: bigint;
      allocated: bigint;
      freed: bigint;
    },
    private readonly actors: ReadonlyMap<string, Mailbox>,
  ) {
    this.hot = ["1", "true", "yes", "on", "hot"].includes(setting ?? "");
  }

  completedTurn(): void {
    if (this.hot) this.turns++;
  }

  stringCopied(bytes: number): void {
    if (this.hot) this.stringBytes += BigInt(bytes);
  }

  collectionRetained(): void {
    if (this.hot) this.retains++;
  }

  collectionTraversed(slots: number): void {
    if (this.hot) this.traversedSlots += BigInt(slots);
  }

  collectionDetached(elements = 0, width = 0n, slots = elements): void {
    if (!this.hot) return;
    this.detaches++;
    this.copiedElements += BigInt(elements);
    this.copiedBytes += BigInt(elements) * width;
    this.collectionTraversed(slots);
  }

  record(actor: Mailbox, loss: Loss, count = 1): void {
    if (!this.hot || !count) return;
    let row = this.counts.get(actor);
    if (!row) {
      row = new Map();
      this.counts.set(actor, row);
    }
    const delta = BigInt(count);
    row.set(loss, (row.get(loss) ?? 0n) + delta);
    if (loss === "mailbox.dropped_on_stop_total")
      this.retired.set(
        actor.layout,
        (this.retired.get(actor.layout) ?? 0n) + delta,
      );
  }

  series(): string {
    return [...gauges, ...counters, ...losses, terminal].join("\n") + "\n";
  }

  private live(): Mailbox[] {
    return [...this.actors.values()].filter((actor) => actor.alive);
  }

  read(name: string, live?: Mailbox[]): bigint {
    if (name === "observe.hot_enabled") return this.hot ? 1n : 0n;
    if (name === "heap.live_bytes") return this.measure().live;
    if (this.hot) {
      if (name === "actors.turns_total") return this.turns;
      if (name === "string.copied_bytes_total") return this.stringBytes;
      if (name === "collection.retains_total") return this.retains;
      if (name === "collection.detaches_total") return this.detaches;
      if (name === "collection.copied_elements_total")
        return this.copiedElements;
      if (name === "collection.copied_bytes_total") return this.copiedBytes;
      if (name === "collection.traversed_slots_total")
        return this.traversedSlots;
      if (name === "heap.allocated_total") return this.measure().allocated;
      if (name === "heap.freed_total") return this.measure().freed;
    }
    if (name === "scheduler.queue_depth")
      return BigInt(this.scheduler.queueDepth);
    if (name === "scheduler.runnable_actors")
      return BigInt(this.scheduler.runnableActors(this.actors));
    if (!gauges.includes(name)) return -1n;
    const actors = live ?? this.live();
    if (name === "actors.live") return BigInt(actors.length);
    const depths = actors.map((actor) => actor.mailbox.length);
    if (name === "mailbox.depth")
      return BigInt(depths.reduce((sum, n) => sum + n, 0));
    depths.sort((a, b) => a - b);
    const rank =
      name === "mailbox.depth_max"
        ? depths.length
        : Math.ceil((depths.length * 99) / 100);
    return BigInt(depths[rank - 1] ?? 0);
  }

  scrape(): string {
    const actors = this.live();
    let text = "";
    const heap = this.measure();
    for (const name of gauges) {
      const key = name.replaceAll(".", "_");
      text += `# TYPE ${key} gauge\n${key} ${name === "heap.live_bytes" ? heap.live : this.read(name, actors)}\n`;
    }
    if (!this.hot) return text;
    for (const name of counters) {
      const key = name.replaceAll(".", "_");
      const value =
        name === "heap.allocated_total"
          ? heap.allocated
          : name === "heap.freed_total"
            ? heap.freed
            : this.read(name);
      text += `# TYPE ${key} counter\n${key} ${value}\n`;
    }
    for (const name of losses) {
      const key = name.replaceAll(".", "_");
      text += `# TYPE ${key} counter\n`;
      for (const actor of actors) {
        const count = this.counts.get(actor)?.get(name) ?? 0n;
        text += `${key}{actor="${actor.identity}"} ${count}\n`;
      }
    }
    const key = terminal.replaceAll(".", "_");
    text += `# TYPE ${key} counter\n`;
    // The VM dispatches by the compiler's actor layout ID.
    for (const [layout, count] of [...this.retired].sort(
      ([a], [b]) => a.id - b.id,
    )) {
      const label = layout.name
        .replaceAll("\\", "\\\\")
        .replaceAll('"', '\\"')
        .replaceAll("\n", "\\n");
      text += `${key}{dispatch="0x${layout.id.toString(16)}",actor_type="${label}"} ${count}\n`;
    }
    return text;
  }
}
