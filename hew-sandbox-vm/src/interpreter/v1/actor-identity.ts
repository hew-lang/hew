import type { VmValue } from "../values.js";

export type ActorHandle = Extract<VmValue, { kind: "actor" }>;

/** Scheduler enumeration owns live incarnations. Once an actor ends, only
 * holders of its immutable handle need to observe the terminal outcome. */
export class ActorRegistry<T extends { handle: ActorHandle }> {
  readonly live = new Map<string, T>();
  private readonly retired = new WeakMap<ActorHandle, T>();

  register(actor: T): void {
    this.live.set(actor.handle.id, actor);
  }

  retire(actor: T): void {
    this.live.delete(actor.handle.id);
    this.retired.set(actor.handle, actor);
  }

  /** A retired set role keeps its terminal answer only while a program
   * holds that handle. Its former slot can leave the supervisor roster. */
  retireRole(handle: ActorHandle, last: T): void {
    this.retired.set(handle, last);
  }

  resolve(handle: ActorHandle): T | undefined {
    return this.live.get(handle.id) ?? this.retired.get(handle);
  }
}

/** Role handles retain their own identity independently of their occupant. */
export function actorIdentical(
  left: VmValue | undefined,
  right: VmValue | undefined,
): boolean {
  if (
    (left?.kind !== "actor" && left?.kind !== "supervisor") ||
    (right?.kind !== "actor" && right?.kind !== "supervisor")
  )
    throw new Error("actor identity requires actor or supervisor handles");
  return left.kind === right.kind && left.id === right.id;
}
