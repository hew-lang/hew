import type { VmValue } from "../values.js";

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

/** An actor identity as diagnostics show it, `slot.generation`, matching the
 *  native runtime. The VM never reuses an identity, so each actor is the first
 *  generation of its own slot; zero names no actor. */
export function actorLabel(identity: bigint): string {
  return identity === 0n ? "0" : `${identity}.1`;
}
