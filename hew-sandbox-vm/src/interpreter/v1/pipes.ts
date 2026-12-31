import { type VmValue } from "../values.js";
import { HeapExceeded } from "./managed-budget.js";

interface PendingSend {
  value: VmValue;
  complete(status: number): void;
}

interface PendingRead {
  complete(
    value: VmValue | null,
    fault: string | null,
    released?: () => void,
  ): void;
}

interface Envelope {
  value: VmValue;
  terminal?: boolean;
  release?: () => void;
}

interface Receiver {
  owner: object;
  acquire(envelope: Envelope): () => void;
  refused(): void;
}

/** Regular files are always selectable. Only an accepted receive advances
 * a cursor. A cancelled read can therefore discard its snapshot. */
export interface FileSource {
  pull(): Promise<{ value: VmValue; accept(): void } | null>;
  timeoutPending: boolean;
}

interface Pipe {
  pendingStart?: {
    payload: VmValue;
    started: boolean;
    start: () => void;
    pause: () => void;
    withdraw: () => void;
  };
  acknowledge?: () => void;
  terminalResult?: {
    bound: boolean;
    dead: VmValue;
    timedOut: VmValue;
    errTag: number;
    declared: boolean;
  };
  readExpired?: boolean;
  source?: FileSource;
  capacity: number;
  queue: Envelope[];
  receiver?: Receiver;
  sinks: number;
  readerOpen: boolean;
  fault: string | null;
  sending: PendingSend[];
  reading: PendingRead[];
  observers: Set<() => void>;
}

interface Half {
  pipe: Pipe;
  kind: "sink" | "stream";
  open: boolean;
  retiring?: Array<() => void>;
  watchView?: boolean;
}

// Borrowing copies the immutable handle with its endpoint. Keeping that
// endpoint on the value lets an idle VM release every retired watch view.
const endpoint = Symbol("pipe endpoint");
type PipeHandle = Extract<VmValue, { kind: "stream" | "sink" }> & {
  [endpoint]: Half;
};

export function isPipeHandle(value: VmValue): value is PipeHandle {
  return endpoint in value;
}

/// The VM's one bounded pipe substrate. Selection observes readiness; only
/// the winning receive removes an item. Values transfer without a snapshot.
export class Pipes {
  private readonly pairs = new Map<string, Pipe>();
  private next = 0;
  private managedReceivers = 0;

  get hasManagedReceivers(): boolean {
    return this.managedReceivers !== 0;
  }

  private empty(capacity: number): Pipe {
    return {
      capacity,
      queue: [],
      sinks: 0,
      readerOpen: true,
      fault: null,
      sending: [],
      reading: [],
      observers: new Set(),
    };
  }

  create(id: string, capacity: number): VmValue {
    this.pairs.set(id, this.empty(capacity));
    return { kind: "channel", id };
  }

  // An on-demand source has a reader but no sending half or queued data.
  fromSource(pull: FileSource["pull"] | null): VmValue {
    const pipe = this.empty(0);
    if (pull) pipe.source = { pull, timeoutPending: false };
    return this.half(pipe, "stream", pull !== null);
  }

  source(value: VmValue): FileSource | undefined {
    return this.get(value).pipe.source;
  }

  /** A delivered transport error or EOF ends this reader without another pull. */
  finishSource(value: VmValue): void {
    this.get(value).pipe.source = undefined;
  }

  freePair(pair: VmValue): void {
    if (pair.kind === "channel") this.pairs.delete(pair.id);
  }

  hasPair(pair: VmValue): boolean {
    return pair.kind === "channel" && this.pairs.has(pair.id);
  }

  extract(pair: VmValue, kind: "sink" | "stream"): VmValue {
    if (pair.kind !== "channel") throw new Error("pipe pair is not a channel");
    const pipe = this.pairs.get(pair.id);
    if (!pipe) throw new Error("pipe pair does not exist");
    return this.half(pipe, kind);
  }

  private half(pipe: Pipe, kind: "sink" | "stream", open = true): VmValue {
    const id = `pipe-half:${++this.next}`;
    const value: PipeHandle = {
      kind,
      channelId: id,
      [endpoint]: { pipe, kind, open },
    };
    if (kind === "sink" && open) pipe.sinks += 1;
    return value;
  }

  private get(value: VmValue): Half {
    if (!isPipeHandle(value)) throw new Error("expected a pipe half");
    return value[endpoint];
  }

  cloneSink(value: VmValue): VmValue {
    const half = this.get(value);
    if (half.kind !== "sink")
      throw new Error("cannot clone a stream as a sink");
    return this.half(half.pipe, "sink", half.open);
  }

  watchStateReader(value: VmValue): VmValue {
    const source = this.get(value);
    if (source.kind !== "stream" || source.watchView || !source.open)
      throw new Error("machine state requires its original stream");
    const view = this.half(source.pipe, "stream");
    this.get(view).watchView = true;
    return view;
  }

  /** Claim before removing the token. A budget refusal leaves the original
   * queue, including its managed receipt, unchanged. */
  claimWatchState(
    value: VmValue,
    park: boolean,
    claim: (item: VmValue | null) => void,
  ): boolean {
    if (!isPipeHandle(value) || !value[endpoint].watchView) return false;
    const half = value[endpoint];
    const item = half.pipe.queue[0];
    if (
      !item &&
      park &&
      half.pipe.readerOpen &&
      half.pipe.sinks > 0 &&
      !half.pipe.fault
    )
      return false;
    claim(item?.value ?? null);
    if (item) {
      half.pipe.queue.shift();
      item.release?.();
      this.flush(half.pipe);
    }
    return true;
  }

  isClosed(value: VmValue): boolean {
    return !this.get(value).open;
  }

  identity(value: VmValue): object {
    return this.get(value).pipe;
  }

  /** Only the last live sender can prove a dependency on its holder. */
  soleSender(stream: VmValue, sink: VmValue): boolean {
    if (sink.kind !== "sink" || !isPipeHandle(sink)) return false;
    const half = sink[endpoint];
    return (
      half.open && half.pipe.sinks === 1 && half.pipe === this.get(stream).pipe
    );
  }

  deferStart(
    sink: VmValue,
    payload: VmValue,
    start: () => void,
    pause: () => void,
    withdraw: () => void,
    acknowledge: () => void,
  ): void {
    const pipe = this.get(sink).pipe;
    pipe.pendingStart = { payload, started: false, start, pause, withdraw };
    pipe.acknowledge = acknowledge;
  }

  start(value: VmValue): void {
    const pending = this.get(value).pipe.pendingStart;
    if (pending && !pending.started && !this.get(value).pipe.readExpired) {
      pending.started = true;
      pending.start();
    }
  }

  pauseStart(value: VmValue): void {
    const pending = this.get(value).pipe.pendingStart;
    if (pending && pending.started) {
      pending.started = false;
      pending.pause();
    }
  }

  submitted(value: VmValue): void {
    this.get(value).pipe.pendingStart = undefined;
  }

  private acknowledge(pipe: Pipe): void {
    const done = pipe.acknowledge;
    pipe.acknowledge = undefined;
    done?.();
  }

  /** Keep the hidden sink open until the adapter knows the final outcome.
   * A request discarded before its turn publishes Dead. */
  prepareStreamResult(
    sink: VmValue,
    dead: VmValue,
    timedOut: VmValue,
    errTag: number,
  ): void {
    this.get(sink).pipe.terminalResult = {
      bound: false,
      dead,
      timedOut,
      errTag,
      declared: false,
    };
  }

  awaitsStreamResult(value: VmValue): boolean {
    return this.get(value).pipe.terminalResult?.declared === false;
  }

  expireStreamResult(value: VmValue): void {
    const pipe = this.get(value).pipe;
    if (pipe.terminalResult?.declared !== false || pipe.queue.length > 0)
      return;
    pipe.pendingStart?.withdraw();
    pipe.readExpired = true;
    this.finishStreamResult(value, pipe.terminalResult.timedOut);
  }

  bindStreamResult(sink: VmValue): void {
    const result = this.get(sink).pipe.terminalResult;
    if (result) result.bound = true;
  }

  finishStreamResult(sink: VmValue, error?: VmValue): void {
    const pipe = this.get(sink).pipe;
    if (!pipe.terminalResult) return;
    if (pipe.terminalResult.declared) error = undefined;
    pipe.terminalResult = undefined;
    // The handler and each enclosing interceptor own a hidden sink.
    // Their individual releases defer the entire turn's EOF to this point.
    pipe.sinks = 0;
    if (error && pipe.readerOpen) {
      const envelope = this.admit(pipe, error);
      if (envelope) {
        const reader = pipe.reading.shift();
        envelope.terminal = true;
        if (reader) this.deliver(pipe, envelope, reader.complete);
        else pipe.queue.push(envelope);
      }
    }
    this.flush(pipe);
  }

  close(value: VmValue, fault: string | null = null): VmValue[] {
    const half = this.get(value);
    if (!half.open) return [];
    const discarded: VmValue[] = [];
    half.open = false;
    if (half.watchView) return [];
    if (half.kind === "sink") {
      // A terminal actor outcome already closed every hidden sink.
      if (half.pipe.sinks === 0) return [];
      const result = half.pipe.terminalResult;
      if (result) {
        if (!result.bound) this.finishStreamResult(value, result.dead);
        return [];
      }
      half.pipe.sinks -= 1;
      half.pipe.fault ??= fault;
    } else {
      half.pipe.readerOpen = false;
      const pending = half.pipe.pendingStart;
      if (pending) {
        half.pipe.pendingStart = undefined;
        pending.withdraw();
        discarded.push(pending.payload);
      }
      this.acknowledge(half.pipe);
      half.pipe.source = undefined;
      if (half.pipe.receiver) this.managedReceivers--;
      half.pipe.receiver = undefined;
      for (const item of half.pipe.queue.splice(0)) {
        discarded.push(item.value);
        if (item.release) (half.retiring ??= []).push(item.release);
      }
    }
    this.flush(half.pipe);
    return discarded;
  }

  finishClose(value: VmValue): void {
    if (!isPipeHandle(value)) return;
    for (const release of value[endpoint].retiring?.splice(0) ?? []) release();
  }

  /** Called only after ownership acquisition succeeds. The receiving half
   * carries queued envelopes; producer aliases never acquire them. */
  bind(value: VmValue, receiver?: Receiver): void {
    const half = this.get(value);
    if (
      !half.open ||
      half.watchView ||
      half.kind !== "stream" ||
      half.pipe.receiver?.owner === receiver?.owner
    )
      return;
    this.managedReceivers += Number(!!receiver) - Number(!!half.pipe.receiver);
    half.pipe.receiver = receiver;
    for (const envelope of half.pipe.queue) {
      const release = receiver?.acquire(envelope);
      envelope.release?.();
      envelope.release = release;
    }
  }

  private admit(pipe: Pipe, value: VmValue): Envelope | null {
    const envelope = { value } as Envelope;
    try {
      envelope.release = pipe.receiver?.acquire(envelope);
      if (
        pipe.terminalResult &&
        value.kind === "enum" &&
        value.tag === pipe.terminalResult.errTag
      ) {
        pipe.terminalResult.declared = true;
        envelope.terminal = true;
      }
      return envelope;
    } catch (error) {
      if (!(error instanceof HeapExceeded)) throw error;
      // Acquisition is atomic. A refused recipient follows its existing
      // checked failure path while the producer still owns the item.
      pipe.readerOpen = false;
      pipe.fault = "actor heap limit exceeded";
      pipe.receiver?.refused();
      this.flush(pipe);
      return null;
    }
  }

  peerClosed(value: VmValue): boolean {
    const pipe = this.get(value).pipe;
    return !pipe.readerOpen || !!pipe.readExpired;
  }

  readable(value: VmValue): boolean {
    const pipe = this.get(value).pipe;
    return (
      pipe.queue.length > 0 ||
      pipe.sending.length > 0 ||
      pipe.sinks === 0 ||
      pipe.fault !== null ||
      !pipe.readerOpen
    );
  }

  observe(value: VmValue, changed: () => void): () => void {
    const observers = this.get(value).pipe.observers;
    observers.add(changed);
    return () => observers.delete(changed);
  }

  /** Only a committed read releases the turn. A queued failure survives
   * handler cleanup and a losing selection leaves it untouched. */
  private deliver(
    pipe: Pipe,
    envelope: Envelope,
    complete: PendingRead["complete"],
  ): void {
    if (envelope.terminal) this.acknowledge(pipe);
    complete(envelope.value, null, envelope.release);
  }

  send(
    value: VmValue,
    item: VmValue,
    park: boolean,
    complete: (status: number) => void,
  ): () => void {
    const half = this.get(value);
    const pipe = half.pipe;
    if (!half.open || !pipe.readerOpen || pipe.readExpired) {
      complete(1);
      return () => {};
    }
    if (pipe.reading.length > 0) {
      const envelope = this.admit(pipe, item);
      if (!envelope) {
        complete(1);
        return () => {};
      }
      this.deliver(pipe, envelope, pipe.reading.shift()!.complete);
      complete(0);
    } else if (pipe.queue.length < pipe.capacity) {
      const envelope = this.admit(pipe, item);
      if (!envelope) {
        complete(1);
        return () => {};
      }
      pipe.queue.push(envelope);
      complete(0);
    } else if (!park) {
      complete(2);
    } else {
      const pending = { value: item, complete };
      pipe.sending.push(pending);
      this.notify(pipe);
      return () => {
        const index = pipe.sending.indexOf(pending);
        if (index >= 0) pipe.sending.splice(index, 1);
      };
    }
    this.notify(pipe);
    return () => {};
  }

  receive(
    value: VmValue,
    park: boolean,
    complete: PendingRead["complete"],
  ): () => void {
    const half = this.get(value);
    const pipe = half.pipe;
    if (pipe.queue.length > 0) {
      const envelope = pipe.queue.shift()!;
      this.deliver(pipe, envelope, complete);
      this.flush(pipe);
    } else if (pipe.sending.length > 0) {
      const sender = pipe.sending.shift()!;
      const envelope = this.admit(pipe, sender.value);
      if (envelope) {
        this.deliver(pipe, envelope, complete);
        sender.complete(0);
      } else {
        complete(null, pipe.fault);
        sender.complete(1);
      }
    } else if (
      pipe.fault !== null ||
      pipe.sinks === 0 ||
      !pipe.readerOpen ||
      !park
    ) {
      if (!pipe.sinks && pipe.fault === null) this.acknowledge(half.pipe);
      complete(null, pipe.fault);
    } else {
      const pending = { complete };
      pipe.reading.push(pending);
      return () => {
        const index = pipe.reading.indexOf(pending);
        if (index >= 0) pipe.reading.splice(index, 1);
      };
    }
    this.notify(pipe);
    return () => {};
  }

  private flush(pipe: Pipe): void {
    if (!pipe.readerOpen || pipe.readExpired) {
      for (const sender of pipe.sending.splice(0)) sender.complete(1);
    } else {
      while (
        pipe.sending.length > 0 &&
        (pipe.reading.length > 0 || pipe.queue.length < pipe.capacity)
      ) {
        const sender = pipe.sending.shift()!;
        const envelope = this.admit(pipe, sender.value);
        if (!envelope) {
          sender.complete(1);
          break;
        }
        const reader = pipe.reading.shift();
        if (reader) this.deliver(pipe, envelope, reader.complete);
        else pipe.queue.push(envelope);
        sender.complete(0);
      }
    }
    // Native delivers accepted queued items before exposing a producer fault.
    if (
      pipe.queue.length === 0 &&
      (pipe.sinks === 0 || pipe.fault !== null || !pipe.readerOpen)
    ) {
      if (pipe.reading.length && !pipe.sinks && pipe.fault === null)
        this.acknowledge(pipe);
      for (const reader of pipe.reading.splice(0))
        reader.complete(null, pipe.fault);
    }
    this.notify(pipe);
  }

  private notify(pipe: Pipe): void {
    for (const observer of [...pipe.observers]) observer();
  }

  /** Only the reader owns an unopened request and queued items. */
  managedRetained(value: VmValue): {
    identity: object;
    request?: VmValue;
    queued: readonly { value: VmValue }[];
  } {
    const half = this.get(value);
    return {
      identity: !half.watchView && half.kind === "stream" ? half.pipe : half,
      request:
        half.open && half.kind === "stream" && !half.watchView
          ? half.pipe.pendingStart?.payload
          : undefined,
      queued:
        !half.watchView && half.open && half.kind === "stream"
          ? half.pipe.queue
          : [],
    };
  }
}
