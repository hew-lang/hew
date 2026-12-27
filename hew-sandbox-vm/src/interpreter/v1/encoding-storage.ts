import type { EncodingFormat, EncodingNode } from "./encoding-values.js";
import {
  HeapExceeded,
  type ManagedBacking,
  type ManagedProjection,
} from "./managed-budget.js";

const UTF8_ENCODER = new TextEncoder();
const JSON_NODE_BYTES = 12n;

/** Shared heap string backing (mirroring native `Arc<str>` for >22-byte strings and keys). */
export interface JsonStringBacking {
  kind: "string";
  owners: number;
  bytes: bigint;
}

/** Shared copy-on-write JSON backing node (mirroring native `Arc` backings). */
export type JsonBacking =
  | JsonStringBacking
  | {
      kind: "array";
      owners: number;
      bytes: bigint;
      capacity: number;
      items: Array<JsonBacking | null>;
      itemHandleBytes: bigint[];
    }
  | {
      kind: "object";
      owners: number;
      bytes: bigint;
      entries: Array<{
        key: string;
        keyBacking: JsonStringBacking | null;
        value: JsonBacking | null;
        valueHandleBytes: bigint;
      }>;
    };

/** Mirror native `Arc::drop`: decrement owners and release children when zero. */
function releaseJsonBacking(backing: JsonBacking | null | undefined): void {
  if (!backing) return;
  backing.owners--;
  if (backing.owners > 0) return;
  if (backing.kind === "array") {
    for (const item of backing.items) releaseJsonBacking(item);
  } else if (backing.kind === "object") {
    for (const entry of backing.entries) {
      releaseJsonBacking(entry.keyBacking);
      releaseJsonBacking(entry.value);
    }
  }
}

type JsonBackingDescriptor =
  | null
  | { kind: "string"; bytes: string }
  | {
      kind: "array";
      bytes: string;
      capacity: string;
      items: JsonBackingDescriptor[];
      item_handle_bytes: string[];
    }
  | {
      kind: "object";
      bytes: string;
      entries: Array<[string | null, JsonBackingDescriptor, string]>;
    };

export interface JsonManagedTree {
  handle_bytes: string;
  backing: JsonBackingDescriptor;
}

export interface LegacyManagedTree {
  bytes: string;
  copy_bytes: string;
  shared_copy: boolean;
  capacities: unknown;
}

export type ManagedTree = JsonManagedTree | LegacyManagedTree;

export interface EncodingStorage {
  owners: number;
  bytes?: bigint;
  copyBytes?: bigint;
  capacities?: unknown;
  sharedCopy?: boolean;
  /** Distinct outer handle identity and width for JSON shared-subtree trees. */
  jsonHandle?: object;
  jsonHandleBytes?: bigint;
  jsonBacking?: JsonBacking | null;
}

export interface EncodingOwner {
  kind: "encoding";
  format: EncodingFormat;
  value: EncodingNode | null;
  storage?: EncodingStorage;
  bridge?: (request: string) => string;
  prepareMutation?: (
    replacement: EncodingOwner,
    detached: boolean,
    retired?: EncodingOwner,
  ) => void;
}

function isJsonManaged(managed: ManagedTree): managed is JsonManagedTree {
  return "handle_bytes" in managed;
}

function instantiateJsonBacking(
  desc: JsonBackingDescriptor,
  node: EncodingNode | null,
): JsonBacking | null {
  if (!desc) return null;
  switch (desc.kind) {
    case "string":
      return { kind: "string", owners: 1, bytes: BigInt(desc.bytes) };
    case "array": {
      const nodeItems = node?.[0] === "array" ? node[1] : [];
      return {
        kind: "array",
        owners: 1,
        bytes: BigInt(desc.bytes),
        capacity: Number(desc.capacity),
        items: desc.items.map((item, i) =>
          instantiateJsonBacking(item, nodeItems[i] ?? null),
        ),
        itemHandleBytes: desc.item_handle_bytes.map((b) => BigInt(b)),
      };
    }
    case "object": {
      const nodeEntries = node?.[0] === "object" ? node[1] : [];
      return {
        kind: "object",
        owners: 1,
        bytes: BigInt(desc.bytes),
        entries: desc.entries.map(([keyBytes, valDesc, valHandleBytes], i) => {
          const pair = nodeEntries[i];
          return {
            key: pair ? pair[0] : "",
            keyBacking:
              keyBytes != null
                ? { kind: "string", owners: 1, bytes: BigInt(keyBytes) }
                : null,
            value: instantiateJsonBacking(valDesc, pair ? pair[1] : null),
            valueHandleBytes: BigInt(valHandleBytes),
          };
        }),
      };
    }
  }
}

function serializeJsonBackingMeta(
  backing: JsonBacking | null | undefined,
): unknown {
  if (!backing) return null;
  switch (backing.kind) {
    case "string":
      return null;
    case "array":
      return {
        capacity: String(backing.capacity),
        items: backing.items.map(serializeJsonBackingMeta),
      };
    case "object":
      return {
        entries: backing.entries.map((entry) => [
          null,
          serializeJsonBackingMeta(entry.value),
        ]),
      };
  }
}

function projectJsonBacking(backing: JsonBacking): ManagedBacking {
  switch (backing.kind) {
    case "string":
      return { identity: backing, bytes: backing.bytes };
    case "array": {
      const children: ManagedBacking[] = [];
      for (const item of backing.items) {
        if (item) children.push(projectJsonBacking(item));
      }
      return { identity: backing, bytes: backing.bytes, children };
    }
    case "object": {
      const children: ManagedBacking[] = [];
      for (const entry of backing.entries) {
        if (entry.keyBacking)
          children.push({
            identity: entry.keyBacking,
            bytes: entry.keyBacking.bytes,
          });
        if (entry.value) children.push(projectJsonBacking(entry.value));
      }
      return { identity: backing, bytes: backing.bytes, children };
    }
  }
}

export function projectEncoding(value: EncodingOwner): ManagedProjection {
  const retained = encodingStorage(value);
  if (value.value === null) {
    return {
      identity: retained.jsonHandle ?? retained,
      bytes: 0n,
      children: [],
    };
  }
  if (value.format === "Json" && retained.jsonHandleBytes != null) {
    const handle = (retained.jsonHandle ??= {});
    return {
      identity: handle,
      bytes: retained.jsonHandleBytes,
      children: [],
      backings: retained.jsonBacking
        ? [projectJsonBacking(retained.jsonBacking)]
        : [],
    };
  }
  return {
    identity: retained,
    bytes: retained.bytes!,
    children: [],
  };
}

export function extractObjectKeys(value: EncodingOwner): EncodingOwner {
  const node = value.value;
  if (value.format === "Json" && value.bridge && node?.[0] === "object") {
    const retained = encodingStorage(value);
    const objBacking = retained.jsonBacking;
    const keyNodes: EncodingNode[] = node[1].map(([key]) => ["string", key]);
    if (
      !objBacking ||
      objBacking.kind !== "object" ||
      objBacking.entries.length === 0
    ) {
      return {
        kind: "encoding",
        format: "Json",
        value: ["array", []],
        bridge: value.bridge,
        storage: {
          owners: 1,
          jsonHandle: {},
          jsonHandleBytes: JSON_NODE_BYTES,
          jsonBacking: null,
        },
      };
    }
    let shallowBytes = BigInt(objBacking.entries.length) * JSON_NODE_BYTES;
    const items: Array<JsonBacking | null> = [];
    const itemHandleBytes: bigint[] = [];
    for (const entry of objBacking.entries) {
      if (entry.keyBacking) {
        entry.keyBacking.owners++;
        items.push(entry.keyBacking);
        itemHandleBytes.push(JSON_NODE_BYTES);
      } else {
        const inlineLen = BigInt(UTF8_ENCODER.encode(entry.key).length);
        shallowBytes += inlineLen;
        items.push(null);
        itemHandleBytes.push(JSON_NODE_BYTES + inlineLen);
      }
    }
    return {
      kind: "encoding",
      format: "Json",
      value: ["array", keyNodes],
      bridge: value.bridge,
      storage: {
        owners: 1,
        jsonHandle: {},
        jsonHandleBytes: JSON_NODE_BYTES,
        jsonBacking: {
          kind: "array",
          owners: 1,
          bytes: shallowBytes,
          capacity: objBacking.entries.length,
          items,
          itemHandleBytes,
        },
      },
    };
  }
  return encodingOwner(
    value.format,
    node?.[0] === "object"
      ? ["array", node[1].map(([key]) => ["string", key])]
      : node?.[0] === "mapping"
        ? ["array", node[1].map(([key]) => structuredClone(key))]
        : null,
    value.bridge,
  );
}

export function extractEncoding(
  value: EncodingOwner,
  child: EncodingNode | null,
  path: number[],
): EncodingOwner {
  if (!value.bridge || child === null)
    return encodingOwner(value.format, structuredClone(child), value.bridge);
  if (value.format === "Json") {
    const retained = encodingStorage(value);
    const parentBacking = retained.jsonBacking;
    let childBacking: JsonBacking | null = null;
    let childHandleBytes: bigint | undefined;
    if (parentBacking?.kind === "object" && path.length === 2) {
      const entry = parentBacking.entries[path[0]!];
      if (entry) {
        childBacking = entry.value;
        childHandleBytes = entry.valueHandleBytes;
      }
    } else if (parentBacking?.kind === "array" && path.length === 2) {
      const idx = path[1]!;
      childBacking = parentBacking.items[idx] ?? null;
      childHandleBytes = parentBacking.itemHandleBytes[idx];
    }
    if (childHandleBytes != null) {
      if (childBacking) childBacking.owners++;
      return {
        kind: "encoding",
        format: "Json",
        value: child,
        bridge: value.bridge,
        storage: {
          owners: 1,
          jsonHandle: {},
          jsonHandleBytes: childHandleBytes,
          jsonBacking: childBacking,
        },
      };
    }
    return encodingOwner("Json", child, value.bridge);
  }
  let capacities = encodingStorage(value).capacities;
  for (const index of path)
    capacities = Array.isArray(capacities) ? capacities[index] : undefined;
  const result = encodingOwner(value.format, child, value.bridge);
  storage(result).capacities = capacities;
  const measured = native(result, "clone");
  return encodingOwner(
    value.format,
    measured.value,
    value.bridge,
    measured.managed,
  );
}

export function encodingOwner(
  format: EncodingFormat,
  value: EncodingNode | null,
  bridge?: EncodingOwner["bridge"],
  managed?: ManagedTree,
): EncodingOwner {
  if (managed && isJsonManaged(managed)) {
    return {
      kind: "encoding",
      format,
      value,
      bridge,
      storage: {
        owners: 1,
        jsonHandle: {},
        jsonHandleBytes: BigInt(managed.handle_bytes),
        jsonBacking: instantiateJsonBacking(managed.backing, value),
      },
    };
  }
  return {
    kind: "encoding",
    format,
    value,
    bridge,
    storage: {
      owners: 1,
      ...(managed
        ? {
            bytes: BigInt(managed.bytes),
            copyBytes: BigInt(managed.copy_bytes),
            capacities: managed.capacities,
            sharedCopy: managed.shared_copy,
          }
        : {}),
    },
  };
}

function storage(value: EncodingOwner): EncodingStorage {
  return (value.storage ??= { owners: 1 });
}

function native(
  value: EncodingOwner,
  operation: string,
  fields: Record<string, unknown> = {},
): { value: EncodingNode | null; managed?: ManagedTree } {
  if (!value.bridge)
    throw new Error(
      "managed encoding storage requires the native codec bridge",
    );
  const st = storage(value);
  const capacities =
    value.format === "Json"
      ? serializeJsonBackingMeta(st.jsonBacking)
      : st.capacities;
  const response = JSON.parse(
    value.bridge(
      JSON.stringify({
        encoding_value: {
          format: value.format,
          operation,
          value: value.value,
          capacities,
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
  return { value: response.value ?? null, managed: response.managed };
}

/** The native provider measures actual typed capacities. The VM retains this
 * backing graph; no JavaScript allocation estimate enters its charge. */
export function encodingStorage(value: EncodingOwner): EncodingStorage {
  const retained = storage(value);
  if (value.format === "Json") {
    if (value.value !== null && retained.jsonHandleBytes == null) {
      const measured = native(value, "retain");
      if (measured.managed && isJsonManaged(measured.managed)) {
        retained.jsonHandle ??= {};
        retained.jsonHandleBytes = BigInt(measured.managed.handle_bytes);
        retained.jsonBacking = instantiateJsonBacking(
          measured.managed.backing,
          measured.value,
        );
      }
    }
    return retained;
  }
  if (value.value !== null && retained.bytes == null) {
    const measured = native(value, "retain");
    const built = encodingOwner(
      value.format,
      measured.value,
      value.bridge,
      measured.managed,
    );
    Object.assign(retained, built.storage, { owners: retained.owners });
  }
  return retained;
}

export function cloneEncoding(
  value: EncodingOwner,
  preview = false,
): EncodingOwner {
  if (value.format === "Json") {
    if (!value.bridge || value.value === null) {
      return encodingOwner(
        value.format,
        structuredClone(value.value),
        value.bridge,
      );
    }
    const retained = encodingStorage(value);
    const backing = retained.jsonBacking ?? null;
    if (!preview && backing) backing.owners++;
    return {
      kind: "encoding",
      format: "Json",
      value: value.value,
      bridge: value.bridge,
      storage: {
        owners: 1,
        jsonHandle: {},
        jsonHandleBytes: retained.jsonHandleBytes,
        jsonBacking: backing,
      },
    };
  }
  const retained =
    value.bridge && value.value !== null
      ? encodingStorage(value)
      : storage(value);
  if (retained.sharedCopy ?? value.format === "Yaml") {
    if (preview) return value;
    retained.owners++;
    return { ...value, storage: retained, prepareMutation: undefined };
  }
  if (value.bridge && value.value !== null) {
    const measured = native(value, "clone");
    return encodingOwner(
      value.format,
      measured.value,
      value.bridge,
      measured.managed,
    );
  }
  return encodingOwner(
    value.format,
    structuredClone(value.value),
    value.bridge,
  );
}

export function releaseEncoding(value: EncodingOwner): void {
  if (value.value !== null) {
    const st = storage(value);
    if (value.format === "Json") {
      releaseJsonBacking(st.jsonBacking);
      st.jsonBacking = null;
    } else {
      st.owners--;
    }
  }
  value.value = null;
}

function spliceJsonMutation(
  operation: "array_push" | "object_set",
  oldBacking: JsonBacking | null,
  childBacking: JsonBacking | null,
  childHandleBytes: bigint,
  newValue: EncodingNode | null,
  newManaged: JsonManagedTree,
  key?: string,
): { newBacking: JsonBacking | null; overwritten: JsonBacking | null } {
  const desc = newManaged.backing;
  if (!desc) return { newBacking: null, overwritten: null };
  if (operation === "array_push" && desc.kind === "array") {
    const prevItems = oldBacking?.kind === "array" ? oldBacking.items : [];
    const prevHandleBytes =
      oldBacking?.kind === "array" ? oldBacking.itemHandleBytes : [];
    return {
      newBacking: {
        kind: "array",
        owners: 1,
        bytes: BigInt(desc.bytes),
        capacity: Number(desc.capacity),
        items: [...prevItems, childBacking],
        itemHandleBytes: [...prevHandleBytes, childHandleBytes],
      },
      overwritten: null,
    };
  }
  if (operation === "object_set" && desc.kind === "object" && key != null) {
    const prevMap = new Map<
      string,
      {
        key: string;
        keyBacking: JsonStringBacking | null;
        value: JsonBacking | null;
        valueHandleBytes: bigint;
      }
    >();
    if (oldBacking?.kind === "object") {
      for (const entry of oldBacking.entries) prevMap.set(entry.key, entry);
    }
    let overwritten: JsonBacking | null = null;
    const nodeEntries = newValue?.[0] === "object" ? newValue[1] : [];
    const entries = desc.entries.map(([keyBytes, , valHandleBytes], i) => {
      const k = nodeEntries[i]![0];
      const prev = prevMap.get(k);
      if (k === key) {
        if (prev) overwritten = prev.value;
        return {
          key: k,
          keyBacking:
            prev != null
              ? prev.keyBacking
              : keyBytes != null
                ? {
                    kind: "string" as const,
                    owners: 1,
                    bytes: BigInt(keyBytes),
                  }
                : null,
          value: childBacking,
          valueHandleBytes: childHandleBytes,
        };
      }
      if (prev) return prev;
      return {
        key: k,
        keyBacking:
          keyBytes != null
            ? { kind: "string" as const, owners: 1, bytes: BigInt(keyBytes) }
            : null,
        value: null,
        valueHandleBytes: BigInt(valHandleBytes),
      };
    });
    return {
      newBacking: {
        kind: "object",
        owners: 1,
        bytes: BigInt(desc.bytes),
        entries,
      },
      overwritten,
    };
  }
  return {
    newBacking: instantiateJsonBacking(desc, newValue),
    overwritten: null,
  };
}

/** Stage the real provider operation before committing either consumed input.
 * A refused copy-on-write detach leaves both trees and aliases unchanged. */
export function mutateEncoding(
  value: EncodingOwner,
  operation: "array_push" | "object_set",
  child: EncodingOwner,
  key?: string,
): boolean {
  if (!value.bridge) {
    if (value.format === "Yaml" && storage(value).owners > 1) {
      storage(value).owners--;
      value.value = structuredClone(value.value);
      value.storage = { owners: 1 };
    }
    if (child.format === "Yaml" && storage(child).owners > 1) {
      storage(child).owners--;
      child.value = structuredClone(child.value);
      child.storage = { owners: 1 };
    }
    if (value.format === "Json") {
      value.value = structuredClone(value.value);
    }
    return false;
  }
  if (value.format === "Json") {
    const retained = encodingStorage(value);
    const childStorage = encodingStorage(child);
    const valid =
      (operation === "object_set" && value.value?.[0] === "object") ||
      (operation === "array_push" && value.value?.[0] === "array");
    if (!valid || child.value === null) {
      releaseEncoding(child);
      return true;
    }
    const oldBacking = retained.jsonBacking ?? null;
    const shared = !!oldBacking && oldBacking.owners > 1;
    const childBacking = childStorage.jsonBacking ?? null;
    const childHandleBytes = childStorage.jsonHandleBytes ?? 12n;
    const measured = native(value, operation, {
      detach: shared,
      child: child.value,
      child_capacities: serializeJsonBackingMeta(childBacking),
      key,
    });
    if (!measured.managed || !isJsonManaged(measured.managed))
      throw new Error("missing JSON managed backing descriptor");
    const { newBacking, overwritten } = spliceJsonMutation(
      operation,
      oldBacking,
      childBacking,
      childHandleBytes,
      measured.value,
      measured.managed,
      key,
    );
    const replacement: EncodingOwner = {
      kind: "encoding",
      format: "Json",
      value: measured.value,
      bridge: value.bridge,
      storage: {
        owners: 1,
        jsonHandle: (retained.jsonHandle ??= {}),
        jsonHandleBytes: BigInt(measured.managed.handle_bytes),
        jsonBacking: newBacking,
      },
    };
    value.prepareMutation?.(replacement, shared, child);
    // Commit: update backing reference counts and consume `child` handle.
    if (shared && oldBacking) {
      oldBacking.owners--;
      // Surviving children and shared key backings are now referenced by both
      // `oldBacking` and `newBacking`.
      if (oldBacking.kind === "array") {
        for (const item of oldBacking.items) if (item) item.owners++;
      } else if (oldBacking.kind === "object") {
        for (const entry of oldBacking.entries) {
          if (entry.keyBacking) entry.keyBacking.owners++;
          if (entry.key !== key && entry.value) entry.value.owners++;
        }
      }
    } else if (overwritten) {
      releaseJsonBacking(overwritten);
    }
    value.value = replacement.value;
    value.storage = replacement.storage;
    // Ownership of `childBacking` transferred to `newBacking`; retire only `child`'s handle.
    childStorage.jsonBacking = null;
    child.value = null;
    return true;
  }
  const retained = encodingStorage(value);
  const childStorage = encodingStorage(child);
  const measured = native(value, operation, {
    detach: retained.sharedCopy && retained.owners > 1,
    child: child.value,
    child_capacities: childStorage.capacities,
    key,
    child_detach: childStorage.sharedCopy && childStorage.owners > 1,
  });
  const replacement = encodingOwner(
    value.format,
    measured.value,
    value.bridge,
    measured.managed,
  );
  value.prepareMutation?.(
    replacement,
    !!retained.sharedCopy && retained.owners > 1,
  );
  retained.owners--;
  value.value = replacement.value;
  value.storage = replacement.storage;
  releaseEncoding(child);
  return true;
}
