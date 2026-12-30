// Host storage a foreign handle grows for the Hew code that drives it. The
// actor whose code grows a deque or protobuf message pays for its whole size,
// until the handle is freed or another actor grows it and takes the charge,
// as the native runtime's `ForeignCharge` does.

import type { ManagedBudget } from "./managed-budget.js";

interface Charge {
  budget?: ManagedBudget;
  bytes: bigint;
}

const charges = new WeakMap<object, Charge>();

/** Charge `handle` at `bytes` to `budget` before it grows to that size;
 * throws HeapExceeded, keeping the previous charge, when it cannot fit. */
export function resizeForeign(
  handle: object,
  budget: ManagedBudget | undefined,
  bytes: bigint,
): void {
  const charge = charges.get(handle) ?? { bytes: 0n };
  if (charge.budget && charge.budget === budget) {
    budget.chargeForeign(handle, bytes);
  } else {
    if (budget && bytes > 0n) budget.chargeForeign(handle, bytes);
    charge.budget?.chargeForeign(handle, 0n);
  }
  charge.budget = budget && bytes > 0n ? budget : undefined;
  charge.bytes = charge.budget ? bytes : 0n;
  charges.set(handle, charge);
}

/** End the charge when the handle is freed. */
export function releaseForeign(handle: object): void {
  charges.get(handle)?.budget?.chargeForeign(handle, 0n);
  charges.delete(handle);
}
