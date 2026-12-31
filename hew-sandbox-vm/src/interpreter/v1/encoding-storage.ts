import { chargeAllocation, ELEMENT_BYTES, SLOT_BYTES } from "../allocation.js";
import type { EncodingNode } from "./encoding-values.js";
import { HeapExceeded } from "./managed-budget.js";

export function encodingNodeBytes(node: EncodingNode | null): number {
  if (!node) return 0;
  let total = 0;
  const stack: EncodingNode[] = [node];
  while (stack.length) {
    const cur = stack.pop()!;
    switch (cur[0]) {
      case "null":
      case "bool":
        total += ELEMENT_BYTES;
        break;
      case "integer":
      case "float":
      case "string":
      case "datetime":
        total += ELEMENT_BYTES + cur[1].length;
        break;
      case "array":
        total += ELEMENT_BYTES + cur[1].length * SLOT_BYTES;
        for (const item of cur[1]) stack.push(item);
        break;
      case "object":
        total += ELEMENT_BYTES + cur[1].length * (ELEMENT_BYTES + SLOT_BYTES);
        for (const [key, child] of cur[1]) {
          total += key.length;
          stack.push(child);
        }
        break;
    }
  }
  return total;
}

export interface EncodingStorage {
  bytes?: bigint;
  capacities?: unknown;
}

/** One data value. Null is the runtime's null handle, not a null value. */
export interface EncodingOwner {
  kind: "encoding";
  value: EncodingNode | null;
  storage?: EncodingStorage;
  bridge?: (request: string) => string;
  prepareMutation?: (
    replacement: EncodingOwner,
    consumed: EncodingOwner,
  ) => void;
}

export interface ManagedTree {
  bytes: string;
  capacities: unknown;
}

export function encodingOwner(
  value: EncodingNode | null,
  bridge?: EncodingOwner["bridge"],
  managed?: ManagedTree,
): EncodingOwner {
  return {
    kind: "encoding",
    value,
    bridge,
    storage: managed
      ? { bytes: BigInt(managed.bytes), capacities: managed.capacities }
      : {},
  };
}

function native(
  value: EncodingOwner,
  operation: "retain" | "array_push" | "object_set",
  fields: Record<string, unknown> = {},
): EncodingOwner {
  if (!value.bridge)
    throw new Error(
      "managed encoding storage requires the native codec bridge",
    );
  const response = JSON.parse(
    value.bridge(
      JSON.stringify({
        encoding_value: {
          operation,
          value: value.value,
          capacities: value.storage?.capacities,
          ...fields,
        },
      }),
    ),
  ) as { value?: EncodingNode | null; managed?: ManagedTree; failure?: string };
  if (response.failure) {
    if (response.failure.includes("capacity overflow"))
      throw new HeapExceeded();
    throw new Error(response.failure);
  }
  return encodingOwner(response.value ?? null, value.bridge, response.managed);
}

/** The native codec measures the tree; no JavaScript allocation estimate
 * enters its charge. */
export function encodingStorage(value: EncodingOwner): EncodingStorage {
  const retained = (value.storage ??= {});
  if (value.value !== null && retained.bytes == null)
    Object.assign(retained, native(value, "retain").storage);
  return retained;
}

/** An independent copy, whose arrays have no spare capacity. */
export function cloneEncoding(value: EncodingOwner): EncodingOwner {
  if (!value.bridge && value.value !== null) {
    chargeAllocation(encodingNodeBytes(value.value));
  }
  return encodingOwner(structuredClone(value.value), value.bridge);
}

export function releaseEncoding(value: EncodingOwner): void {
  value.value = null;
}

/** Stage the native operation before committing either input, so a refused
 * growth leaves both trees unchanged. False means there is no codec bridge. */
export function mutateEncoding(
  value: EncodingOwner,
  operation: "array_push" | "object_set",
  child: EncodingOwner,
  key?: string,
): boolean {
  if (!value.bridge) return false;
  const replacement = native(value, operation, {
    child: child.value,
    child_capacities: child.storage?.capacities,
    key,
  });
  value.prepareMutation?.(replacement, child);
  value.value = replacement.value;
  value.storage = replacement.storage;
  releaseEncoding(child);
  return true;
}
