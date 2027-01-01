/** One frame context's part in an actor's turn. */
export interface TurnContext<T> {
  /** Scheduler identity of the context's frames. */
  readonly id: string;
  /** The actor whose turn it belongs to. A producer follows its consumer. */
  actor: T | null;
  /** Executing or queued, parked outside the graph, or parked on this wait. */
  state: "running" | "outside" | "ended" | TurnWait<T>;
  /** The context whose frame this one runs for. */
  invoker: TurnContext<T> | null;
  /** Contexts that run for this one, which may be suspended until they end. */
  readonly invoked: Set<TurnContext<T>>;
}

export interface TurnWait<T> {
  readonly operation: string;
  /** Actors whose reply, termination or mailbox admission it awaits. */
  readonly targets: readonly T[];
  /** Producers of the same turn whose next item it awaits. */
  readonly producers: readonly TurnContext<T>[];
  /** Tasks it awaits. One of the same turn is a continuation of it anyway. */
  readonly tasks?: readonly TurnContext<T>[];
  /** Fault the wait. One on tasks or producers alone never faults itself. */
  readonly fail?: (path: readonly T[]) => void;
}

/** A stuck turn's dependencies, and the waits of it that a report can fault. */
interface StuckTurn<T> {
  readonly targets: T[];
  readonly waits: TurnWait<T>[];
}

/**
 * Actor turns and what they wait on. A turn is stuck once its handler and every
 * task it forked wait for other actors or for each other, and a wait cycle is a
 * set of stuck turns whose dependencies all lie in it. The step that closes one
 * faults its own wait, or another wait of the cycle when it has none that can.
 * Keys identify incarnations, never role handles.
 */
export class ActorTurns<T> {
  private readonly turns = new Map<T, Set<TurnContext<T>>>();

  constructor(
    /** Whether a context's frame is executing or queued to execute. */
    private readonly scheduled: (context: TurnContext<T>) => boolean,
    private readonly releaseTarget: (actor: T) => T | undefined = () =>
      undefined,
  ) {}

  context(
    id: string,
    actor: T | null,
    invoker: TurnContext<T> | null,
  ): TurnContext<T> {
    while (invoker?.state === "ended") invoker = invoker.invoker;
    const context: TurnContext<T> = {
      id,
      actor,
      state: "running",
      invoker,
      invoked: new Set(),
    };
    invoker?.invoked.add(context);
    return context;
  }

  /** Make a context a continuation of its actor's turn: a handler or a task. */
  join(context: TurnContext<T>): void {
    if (context.actor === null || context.state === "ended") return;
    const turn = this.turns.get(context.actor);
    if (turn) turn.add(context);
    else this.turns.set(context.actor, new Set([context]));
  }

  /** Move a task to the turn of the actor that took over its frame. */
  move(context: TurnContext<T>, actor: T): void {
    const left = context.actor;
    if (left === actor || context.state === "ended") return;
    if (left !== null) {
      const turn = this.turns.get(left);
      if (turn?.delete(context) && turn.size === 0) this.turns.delete(left);
    }
    context.actor = actor;
    this.join(context);
    if (left !== null) this.report(left);
  }

  /** Nothing awaits this context's frame. */
  detach(context: TurnContext<T>): void {
    context.invoker?.invoked.delete(context);
    context.invoker = null;
  }

  /** End a context, after everything that awaited it was woken. */
  end(context: TurnContext<T>): void {
    context.state = "ended";
    const invoker = context.invoker;
    invoker?.invoked.delete(context);
    if (context.actor !== null) {
      const turn = this.turns.get(context.actor);
      if (turn?.delete(context) && turn.size === 0)
        this.turns.delete(context.actor);
    }
    // The invoker is woken next and proceeds, so a context of its own turn
    // ending closes no cycle. Nested cleanup ends one context per level, and
    // walking the whole chain at each would be cubic in its depth.
    if (invoker !== null && invoker.actor === context.actor) return;
    this.reportFrom(context);
  }

  /** A nonblocking pull can return before its producer takes the turn. */
  producerStarted(actor: T): void {
    const reader = this.releaseTarget(actor);
    if (reader !== undefined) this.report(reader);
  }

  /** Park a context on a wait of its turn, and report a cycle it closes. */
  park(context: TurnContext<T>, wait: TurnWait<T>): void {
    context.state = wait;
    this.reportFrom(context, wait);
  }

  /** The last sender can move as soon as work resumes. Its ownership is
   * evidence only for this check at quiescence. */
  checkPipeWait(context: TurnContext<T>, sender: T): boolean {
    if (context.state !== "outside") return false;
    const edge = { operation: "stream read", targets: [sender], producers: [] };
    context.state = edge;
    try {
      return this.reportFrom(context);
    } finally {
      if (context.state === edge) context.state = "outside";
    }
  }

  /** A step of `context` can close a cycle through its turn, or through that
   * of a frame it runs for. */
  private reportFrom(context: TurnContext<T>, closing?: TurnWait<T>): boolean {
    for (
      let running: TurnContext<T> | null = context;
      running !== null;
      running = running.invoker
    )
      if (running.actor !== null && this.report(running.actor, closing))
        return true;
    return false;
  }

  /** The stuck turns reachable from `start`, or null when one can proceed. A
   * turn's next continuation is read only when no dependency found so far
   * refutes the set. */
  private closedSet(start: T): Map<T, StuckTurn<T>> | null {
    const stuck = new Map<T, StuckTurn<T>>();
    const open: Array<{
      contexts: Iterator<TurnContext<T>>;
      actor: T;
      read: StuckTurn<T>;
      visited: number;
    }> = [];
    const visit = (actor: T): boolean => {
      if (stuck.has(actor)) return true;
      // A later message cannot run until the reader releases the
      // producer, even if the body is done or can still run ahead.
      const release = actor !== start ? this.releaseTarget(actor) : undefined;
      const turn =
        release !== undefined
          ? new Set<TurnContext<T>>()
          : this.turns.get(actor);
      if (!turn) return false;
      const read: StuckTurn<T> = { targets: [], waits: [] };
      if (release !== undefined) read.targets.push(release);
      stuck.set(actor, read);
      open.push({ contexts: turn.values(), actor, read, visited: 0 });
      return true;
    };
    if (!visit(start)) return null;
    for (let turn = open.at(-1); turn !== undefined; turn = open.at(-1)) {
      if (turn.visited < turn.read.targets.length) {
        if (!visit(turn.read.targets[turn.visited++]!)) return null;
        continue;
      }
      const context = turn.contexts.next();
      if (context.done) open.pop();
      else if (!this.collect(context.value, turn.actor, turn.read)) return null;
    }
    return stuck.get(start)!.targets.length > 0 ? stuck : null;
  }

  /** Add a context's dependencies, and those of the contexts it runs for or
   * awaits, in depth-first order. False when one can proceed on its own. The
   * walk keeps its own stack: cleanup that nests one frame context per level
   * can be as deep as the frame limit. */
  private collect(
    start: TurnContext<T>,
    actor: T,
    startRead: StuckTurn<T>,
  ): boolean {
    const pending: Array<{ context: TurnContext<T>; read: StuckTurn<T> }> = [
      { context: start, read: startRead },
    ];
    while (pending.length) {
      const { context, read } = pending.pop()!;
      const { state } = context;
      if (state === "outside" || state === "ended") return false;
      // A frame that runs another actor's construction awaits that actor's turn.
      if (context.actor !== null && context.actor !== actor)
        read.targets.push(context.actor);
      if (state === "running") {
        if (this.scheduled(context) || context.invoked.size === 0) return false;
        for (const invoked of [...context.invoked].reverse())
          pending.push({ context: invoked, read });
        continue;
      }
      for (const target of state.targets) read.targets.push(target);
      for (const task of state.tasks ?? [])
        if (task.actor !== null && task.actor !== actor)
          read.targets.push(task.actor);
      if (state.fail) read.waits.push(state);
      // A selection that can fault reports for the producers it awaits.
      const producers = state.fail ? { ...read, waits: [] } : read;
      for (const producer of [...state.producers].reverse())
        pending.push({ context: producer, read: producers });
    }
    return true;
  }

  /** Whether a cycle through `actor`'s turn was reported. */
  private report(actor: T, closing?: TurnWait<T>): boolean {
    const stuck = this.closedSet(actor);
    if (!stuck) return false;
    const turns = [...stuck.values()];
    const wait =
      closing && turns.some((turn) => turn.waits.includes(closing))
        ? closing
        : turns.flatMap((turn) => turn.waits)[0];
    if (!wait) return false;
    const [start] = [...stuck].find(([, turn]) => turn.waits.includes(wait))!;
    const path = [start];
    let next =
      wait.targets[0] ??
      wait.tasks?.[0]?.actor ??
      stuck.get(start)!.targets[0]!;
    while (!path.includes(next)) {
      path.push(next);
      next = stuck.get(next)!.targets[0]!;
    }
    wait.fail!([...path, next]);
    return true;
  }
}
