import { chargeAllocation, ELEMENT_BYTES, SLOT_BYTES } from "../allocation.js";
import {
  cloneValue,
  compareUtf8,
  stringValue,
  UNIT,
  type VmValue,
} from "../values.js";
import type { EncodingOp, EncodingFormat } from "./instructions.generated.js";
import type { ShimHost } from "./shims.js";
import {
  encodingNodeBytes,
  encodingOwner,
  extractEncoding,
  mutateEncoding,
  releaseEncoding,
} from "./encoding-storage.js";

/** Lossless positional bridge to each format's native Value. Null denotes an invalid
 * handle; a live JSON or YAML null is ["null"]. Numeric text retains native kinds. */
export type { EncodingFormat } from "./instructions.generated.js";
export type EncodingNode =
  | ["null"]
  | ["bool", boolean]
  | ["integer" | "float" | "string", string]
  | ["array", EncodingNode[]]
  | ["object", [string, EncodingNode][]]
  | ["mapping", [EncodingNode, EncodingNode][]]
  | ["tagged", string, EncodingNode]
  | ["datetime", string];

type EncodingOwner = Extract<VmValue, { kind: "encoding" }>;
const integer = (value: number | bigint): VmValue => ({
  kind: "i64",
  value: BigInt(value),
});
function checkedValue(
  arg: VmValue | undefined,
  format: EncodingFormat,
): EncodingOwner {
  if (arg?.kind !== "encoding" || arg.format !== format)
    throw new TypeError("encoding operation requires a matching format value");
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
function equal(
  format: EncodingFormat,
  left: EncodingNode | null,
  right: EncodingNode | null,
): boolean {
  if (!left || !right || left[0] !== right[0]) return false;
  switch (left[0]) {
    case "null":
      return true;
    case "float":
      return (
        float(left[1]) === float(right[1] as string) ||
        (format === "Yaml" &&
          Number.isNaN(float(left[1])) &&
          Number.isNaN(float(right[1] as string)))
      );
    case "integer":
      return BigInt(left[1]) === BigInt(right[1]! as string);
    case "datetime":
    case "string":
    case "bool":
      return left[1] === right[1];
    case "array": {
      const items = right[1] as EncodingNode[];
      return (
        left[1].length === items.length &&
        left[1].every((item, i) => equal(format, item, items[i]!))
      );
    }
    case "tagged":
      return (
        left[1] === right[1] && equal(format, left[2], right[2] as EncodingNode)
      );
    case "mapping": {
      const entries = right[1] as [EncodingNode, EncodingNode][];
      return (
        left[1].length === entries.length &&
        left[1].every(([key, child]) => {
          const entry = entries.find(([candidate]) =>
            equal(format, key, candidate),
          );
          return entry !== undefined && equal(format, child, entry[1]);
        })
      );
    }
    case "object": {
      const entries = new Map(right[1] as [string, EncodingNode][]);
      return (
        left[1].length === entries.size &&
        left[1].every(([key, child]) =>
          equal(format, child, entries.get(key) ?? null),
        )
      );
    }
  }
}

export function executeEncoding(
  host: ShimHost,
  format: EncodingFormat,
  operation: EncodingOp,
  args: VmValue[],
): VmValue {
  const owned = (node: EncodingNode | null) =>
    encodingOwner(format, node, host.codecBridge);
  const value = (arg: VmValue | undefined) => checkedValue(arg, format);
  if (operation === "Parse" || operation === "Stringify") {
    if (!host.codecBridge)
      throw new Error(
        "Encoding text operations require the hew-wasm executeCodec bridge",
      );
    const result = JSON.parse(
      host.codecBridge(
        JSON.stringify({
          encoding_value:
            operation === "Parse"
              ? { format, operation: "parse", text: text(args[0]) }
              : { format, operation: "stringify", value: value(args[0]).value },
        }),
      ),
    ) as {
      value?: EncodingNode;
      text?: string;
      error?: string;
      failure?: string;
      managed?: {
        bytes: string;
        copy_bytes: string;
        shared_copy: boolean;
        capacities: unknown;
      };
    };
    if (result.failure) throw new Error(result.failure);
    host.encodingError!(format, result.error ?? "");
    return operation === "Parse"
      ? encodingOwner(
          format,
          result.value ?? null,
          host.codecBridge,
          result.managed,
        )
      : stringValue(result.text ?? "");
  }
  switch (operation) {
    case "LastError":
      return stringValue(host.encodingError!(format));
    case "ObjectNew":
      if (!host.codecBridge) chargeAllocation(ELEMENT_BYTES);
      return owned(format === "Yaml" ? ["mapping", []] : ["object", []]);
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
      const node: EncodingNode | null =
        format !== "Json" || Number.isFinite(arg.value)
          ? ["float", Object.is(arg.value, -0) ? "-0" : String(arg.value)]
          : null;
      if (!host.codecBridge) chargeAllocation(encodingNodeBytes(node));
      return owned(node);
    }
    case "Eq":
      return integer(
        equal(format, value(args[0]).value, value(args[1]).value) ? 1 : 0,
      );
    case "Clone":
      return cloneValue(value(args[0]));
    case "Free":
      releaseEncoding(value(args[0]));
      return UNIT;
    default:
      break;
  }
  const receiver = value(args[0]);
  let node = receiver.value;
  let scalar = node;
  while (scalar?.[0] === "tagged") scalar = scalar[2];
  switch (operation) {
    case "Type":
      return integer(
        node?.[0] === "tagged" || node?.[0] === "datetime"
          ? 7
          : node?.[0] === "mapping"
            ? 6
            : node
              ? [
                  "null",
                  "bool",
                  "integer",
                  "float",
                  "string",
                  "array",
                  "object",
                ].indexOf(node[0])
              : -1,
      );
    case "IntStatus":
      return integer(
        node?.[0] === "integer"
          ? BigInt(node[1]) <= (1n << 63n) - 1n
            ? 1
            : 0
          : -1,
      );
    case "GetBool":
      return integer(scalar?.[0] === "bool" && scalar[1] ? 1 : 0);
    case "GetInt":
      return integer(
        scalar?.[0] === "integer" && BigInt(scalar[1]) <= (1n << 63n) - 1n
          ? BigInt(scalar[1])
          : 0,
      );
    case "GetU64":
      return integer(
        node?.[0] === "integer" && BigInt(node[1]) >= 0 ? BigInt(node[1]) : 0,
      );
    case "GetFloat":
      return {
        kind: "f64",
        value:
          scalar?.[0] === "float" || scalar?.[0] === "integer"
            ? float(scalar[1])
            : 0,
      };
    case "GetString":
      return stringValue(scalar?.[0] === "string" ? scalar[1] : "");
    case "ArrayLen":
      return integer(node?.[0] === "array" ? node[1].length : -1);
    case "GetDatetime":
      return stringValue(node?.[0] === "datetime" ? node[1] : "");
    case "GetField": {
      const index =
        node?.[0] === "object"
          ? node[1].findIndex(([key]) => key === text(args[1]))
          : node?.[0] === "mapping"
            ? node[1].findIndex(
                ([key]) => key[0] === "string" && key[1] === text(args[1]),
              )
            : -1;
      return extractEncoding(
        receiver,
        index < 0 || (node?.[0] !== "object" && node?.[0] !== "mapping")
          ? null
          : node[1][index]![1],
        node?.[0] === "mapping" ? [1, index, 1] : [index, 1],
      );
    }
    case "ArrayGet": {
      const index = Number(BigInt.asIntN(32, number(args[1])));
      return extractEncoding(
        receiver,
        node?.[0] === "array" ? (node[1][index] ?? null) : null,
        [1, index],
      );
    }
    case "ObjectKeys": {
      const keys: EncodingNode | null =
        node?.[0] === "object"
          ? ["array", node[1].map(([key]) => ["string", key])]
          : node?.[0] === "mapping"
            ? ["array", node[1].map(([key]) => structuredClone(key))]
            : null;
      chargeAllocation(encodingNodeBytes(keys));
      return owned(keys);
    }
    case "ObjectSet": {
      const child = value(args[2]),
        key = text(args[1]);
      if (mutateEncoding(receiver, "object_set", child, key)) return receiver;
      node = receiver.value;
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
      if (node?.[0] === "mapping" && child.value) {
        const index = node[1].findIndex(
          ([name]) => name[0] === "string" && name[1] === key,
        );
        chargeAllocation(
          ELEMENT_BYTES + key.length + (index < 0 ? SLOT_BYTES : 0),
        );
        if (index < 0) node[1].push([["string", key], child.value]);
        else node[1][index] = [["string", key], child.value];
      }
      releaseEncoding(child);
      return receiver;
    }
    case "ArrayPush": {
      const child = value(args[1]);
      if (mutateEncoding(receiver, "array_push", child)) return receiver;
      node = receiver.value;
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
