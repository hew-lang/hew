/** Bytes one run may allocate for strings, collections and output. Like the step
 * budget it only ever falls, so the same program always stops at the same
 * place, whatever the JavaScript collector has reclaimed. */
export const DEFAULT_ALLOCATION_BUDGET = 512 * 1024 * 1024;

/** Approximate JavaScript cost of an array slot, a copied element and the
 * objects around a string's bytes. */
export const SLOT_BYTES = 8;
export const ELEMENT_BYTES = 32;
export const STRING_BYTES = 128;

type Meter = {
  chargeAllocation(bytes: number): void;
  readonly remainingAllocation: number;
};
let meter: Meter | undefined;

/** Charge the run that is executing. Storage has no run of its own to ask. */
export function meterAllocations(next: Meter | undefined): void {
  meter = next;
}

/** Call before allocating, so an oversized request never reaches the host. */
export function chargeAllocation(bytes: number): void {
  meter?.chargeAllocation(bytes);
}

/** What the executing run may still allocate. */
export function remainingAllocation(): number {
  return meter?.remainingAllocation ?? Number.POSITIVE_INFINITY;
}
