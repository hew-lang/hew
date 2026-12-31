import { chargeAllocation, ELEMENT_BYTES, SLOT_BYTES } from "../allocation.js";
import {
  cloneValue,
  compareUtf8,
  stringValue,
  UNIT,
  type VmValue,
} from "../values.js";
import type { EncodingOp } from "./instructions.generated.js";
import type { ShimHost } from "./shims.js";
import {
  encodingNodeBytes,
  encodingOwner,
  mutateEncoding,
  releaseEncoding,
  type ManagedTree,
} from "./encoding-storage.js";

/** Lossless positional bridge to the native data value. Null denotes an
 * invalid handle; a live null is ["null"]. Numeric text retains native kinds. */
export type EncodingNode =
  | ["null"]
  | ["bool", boolean]
  | ["integer" | "float" | "string" | "datetime", string]
  | ["array", EncodingNode[]]
  | ["object", [string, EncodingNode][]];

type EncodingOwner = Extract<VmValue, { kind: "encoding" }>;

/** `std.encoding.value.Format`, by the number the Hew module passes. */
const FORMATS = ["Json", "Yaml", "Toml"] as const;
/** By the number `hew_data_type` answers. */
const KINDS: readonly EncodingNode[0][] = [
  "null",
  "bool",
  "integer",
  "float",
  "string",
  "array",
  "object",
  "datetime",
];
const I64_MAX = (1n << 63n) - 1n;

const integer = (value: number | bigint): VmValue => ({
  kind: "i64",
  value: BigInt(value),
});
function owner(arg: VmValue | undefined): EncodingOwner {
  if (arg?.kind !== "encoding")
    throw new TypeError("encoding operation requires a data value");
  return arg;
}
function text(arg: VmValue | undefined): string {
  if (arg?.kind !== "string")
    throw new TypeError("encoding operation requires a string");
  return arg.value;
}
function number(arg: VmValue | undefined): bigint {
  if (arg?.kind !== "i64")
    throw new TypeError("encoding operation requires an integer");
  return arg.value;
}
function equal(left: EncodingNode | null, right: EncodingNode | null): boolean {
  if (!left || !right || left[0] !== right[0]) return false;
  switch (left[0]) {
    case "null":
      return true;
    case "float":
      return float(left[1]) === float(right[1] as string);
    case "array": {
      const items = right[1] as EncodingNode[];
      return (
        left[1].length === items.length &&
        left[1].every((item, i) => equal(item, items[i]!))
      );
    }
    case "object": {
      const entries = new Map(right[1] as [string, EncodingNode][]);
      return (
        left[1].length === entries.size &&
        left[1].every(([key, child]) => equal(child, entries.get(key) ?? null))
      );
    }
    default:
      return left[1] === right[1];
  }
}

function codec(
  host: ShimHost,
  request: Record<string, unknown>,
): { value?: EncodingNode; text?: string; managed?: ManagedTree } {
  if (!host.codecBridge)
    throw new Error(
      "Encoding text operations require the hew-wasm executeCodec bridge",
    );
  const result = JSON.parse(
    host.codecBridge(JSON.stringify({ encoding_value: request })),
  ) as {
    value?: EncodingNode;
    text?: string;
    managed?: ManagedTree;
    error?: string;
    failure?: string;
  };
  if (result.failure) throw new Error(result.failure);
  host.encodingError!(result.error ?? "");
  return result;
}

export function executeEncoding(
  host: ShimHost,
  operation: EncodingOp,
  args: VmValue[],
): VmValue {
  const owned = (node: EncodingNode | null) =>
    encodingOwner(node, host.codecBridge);
  const extracted = (node: EncodingNode | null | undefined) => {
    const target = node ?? null;
    if (!host.codecBridge && target !== null) {
      chargeAllocation(encodingNodeBytes(target));
    }
    return owned(structuredClone(target));
  };
  switch (operation) {
    case "Parse": {
      const result = codec(host, {
        operation: "parse",
        format: FORMATS[Number(number(args[1]))],
        text: text(args[0]),
      });
      return encodingOwner(
        result.value ?? null,
        host.codecBridge,
        result.managed,
      );
    }
    case "Stringify":
      return stringValue(
        codec(host, {
          operation: "stringify",
          format: FORMATS[Number(number(args[1]))],
          value: owner(args[0]).value,
        }).text ?? "",
      );
    case "LastError":
      return stringValue(host.encodingError!());
    case "ObjectNew":
      if (!host.codecBridge) chargeAllocation(ELEMENT_BYTES);
      return owned(["object", []]);
    case "ArrayNew":
      if (!host.codecBridge) chargeAllocation(ELEMENT_BYTES);
      return owned(["array", []]);
    case "FromNull":
      if (!host.codecBridge) chargeAllocation(ELEMENT_BYTES);
      return owned(["null"]);
    case "FromString": {
      const s = text(args[0]);
      if (!host.codecBridge) chargeAllocation(ELEMENT_BYTES + s.length);
      return owned(["string", s]);
    }
    case "FromBool":
      if (!host.codecBridge) chargeAllocation(ELEMENT_BYTES);
      return owned(["bool", number(args[0]) !== 0n]);
    case "FromInt": {
      const s = BigInt.asIntN(64, number(args[0])).toString();
      if (!host.codecBridge) chargeAllocation(ELEMENT_BYTES + s.length);
      return owned(["integer", s]);
    }
    case "FromU64": {
      const s = BigInt.asUintN(64, number(args[0])).toString();
      if (!host.codecBridge) chargeAllocation(ELEMENT_BYTES + s.length);
      return owned(["integer", s]);
    }
    case "FromFloat": {
      const arg = args[0];
      if (arg?.kind !== "f64")
        throw new TypeError("encoding operation requires a float");
      const textValue = Object.is(arg.value, -0) ? "-0" : String(arg.value);
      if (!host.codecBridge) {
        chargeAllocation(ELEMENT_BYTES + textValue.length);
      }
      return owned(["float", textValue]);
    }
    case "Eq":
      return integer(equal(owner(args[0]).value, owner(args[1]).value) ? 1 : 0);
    case "Clone":
      return cloneValue(owner(args[0]));
    case "Free":
      releaseEncoding(owner(args[0]));
      return UNIT;
    default:
      break;
  }
  const receiver = owner(args[0]);
  const node = receiver.value;
  switch (operation) {
    case "Type":
      return integer(node ? KINDS.indexOf(node[0]) : -1);
    case "IntStatus":
      return integer(
        node?.[0] === "integer" ? (BigInt(node[1]) <= I64_MAX ? 1 : 0) : -1,
      );
    case "GetBool":
      return integer(node?.[0] === "bool" && node[1] ? 1 : 0);
    case "GetInt":
      return integer(
        node?.[0] === "integer" && BigInt(node[1]) <= I64_MAX
          ? BigInt(node[1])
          : 0,
      );
    case "GetU64":
      return integer(
        node?.[0] === "integer" && BigInt(node[1]) >= 0 ? BigInt(node[1]) : 0,
      );
    case "GetFloat":
      return { kind: "f64", value: node?.[0] === "float" ? float(node[1]) : 0 };
    case "GetString":
      return stringValue(
        node?.[0] === "string" || node?.[0] === "datetime" ? node[1] : "",
      );
    case "GetField": {
      const key = text(args[1]);
      return extracted(
        node?.[0] === "object"
          ? node[1].find(([name]) => name === key)?.[1]
          : null,
      );
    }
    case "ArrayLen":
      return integer(node?.[0] === "array" ? node[1].length : -1);
    case "ArrayGet":
      return extracted(
        node?.[0] === "array" ? node[1][Number(number(args[1]))] : null,
      );
    case "ObjectKeys": {
      if (node?.[0] === "object") {
        let bytes =
          ELEMENT_BYTES + node[1].length * (ELEMENT_BYTES + SLOT_BYTES);
        for (const [key] of node[1]) bytes += key.length;
        chargeAllocation(bytes);
        return owned(["array", node[1].map(([key]) => ["string", key])]);
      }
      return owned(null);
    }
    case "ObjectSet": {
      const child = owner(args[2]),
        key = text(args[1]);
      if (mutateEncoding(receiver, "object_set", child, key)) return receiver;
      if (node?.[0] === "object" && child.value) {
        const index = node[1].findIndex(([name]) => name === key);
        if (index < 0) {
          chargeAllocation(ELEMENT_BYTES + key.length + SLOT_BYTES);
          node[1].push([key, child.value]);
          node[1].sort(([a], [b]) => compareUtf8(a, b));
        } else {
          chargeAllocation(ELEMENT_BYTES + key.length);
          node[1][index] = [key, child.value];
        }
      }
      releaseEncoding(child);
      return receiver;
    }
    case "ArrayPush": {
      const child = owner(args[1]);
      if (mutateEncoding(receiver, "array_push", child)) return receiver;
      if (node?.[0] === "array" && child.value) {
        chargeAllocation(SLOT_BYTES);
        node[1].push(child.value);
      }
      releaseEncoding(child);
      return receiver;
    }
  }
}

function float(text: string): number {
  return text === "inf" || text === "Infinity"
    ? Infinity
    : text === "-inf" || text === "-Infinity"
      ? -Infinity
      : Number(text);
}
