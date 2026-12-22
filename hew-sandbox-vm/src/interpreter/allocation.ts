/** Bytes one run may allocate for strings and collections. Like the step
 * budget it only ever falls, so the same program always stops at the same
 * place, whatever the JavaScript collector has reclaimed. */
export const DEFAULT_ALLOCATION_BUDGET = 512 * 1024 * 1024;

/** Approximate JavaScript cost of an array slot and of a copied element. */
export const SLOT_BYTES = 8;
export const ELEMENT_BYTES = 32;

type Meter = { chargeAllocation(bytes: number): void };
let meter: Meter | undefined;

/** Charge the run that is executing. Storage has no run of its own to ask. */
export function meterAllocations(next: Meter | undefined): void {
  meter = next;
}

/** Call before allocating, so an oversized request never reaches the host. */
export function chargeAllocation(bytes: number): void {
  meter?.chargeAllocation(bytes);
}
