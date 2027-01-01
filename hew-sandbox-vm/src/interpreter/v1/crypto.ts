import {
  stringValue,
  bytesValue,
  UNIT,
  vectorItems,
  type VmValue,
} from "../values.js";

export type CryptoBridge = (request: string) => string;

type CryptoResult =
  | {
      ok: true;
      bytes?: unknown;
      equal?: unknown;
      value?: unknown;
      code?: unknown;
      detail?: unknown;
    }
  | { ok: false; error?: unknown };

const UTF8_DECODER = new TextDecoder("utf-8");

function byteArrayArg(args: VmValue[], index: number): number[] {
  const value = args[index];
  if (!value || value.kind !== "vector")
    throw new TypeError("crypto operation requires a bytes argument");
  return vectorItems(value).map((item) => {
    if (item.kind !== "i64")
      throw new TypeError("crypto byte element must be an integer");
    const n = Number(item.value);
    if (!Number.isInteger(n) || n < 0 || n > 255)
      throw new RangeError(`crypto byte ${item.value} is outside u8`);
    return n;
  });
}

/**
 * Encode bytes as fixed-width two-character lowercase hex without
 * value-dependent output length, branches, or lookup tables.
 */
export function encodeFixedWidthHex(bytes: readonly number[]): string {
  const ascii = new Uint8Array(bytes.length * 2);
  for (let i = 0; i < bytes.length; i += 1) {
    const byte = bytes[i];
    const hi = (byte >>> 4) & 0x0f;
    const lo = byte & 0x0f;
    ascii[i * 2] = hi + 48 + (((9 - hi) >> 31) & 39);
    ascii[i * 2 + 1] = lo + 48 + (((9 - lo) >> 31) & 39);
  }
  return UTF8_DECODER.decode(ascii);
}

function invokeCryptoRaw(
  bridge: CryptoBridge | undefined,
  request: string,
): Extract<CryptoResult, { ok: true }> {
  if (!bridge)
    throw new Error(
      "crypto operations require the hew-wasm executeCrypto bridge",
    );
  const parsed = JSON.parse(bridge(request)) as CryptoResult;
  if (!parsed || typeof parsed !== "object" || parsed.ok !== true) {
    const message =
      parsed && typeof parsed === "object" && typeof parsed.error === "string"
        ? parsed.error
        : "crypto bridge returned an error";
    throw new Error(message);
  }
  return parsed;
}

function invokeCrypto(
  bridge: CryptoBridge | undefined,
  operation: string,
  encodedArgs: number[][],
): Extract<CryptoResult, { ok: true }> {
  return invokeCryptoRaw(
    bridge,
    JSON.stringify({ operation, args: encodedArgs }),
  );
}

function digestResult(
  bridge: CryptoBridge | undefined,
  operation: "sha256" | "sha384" | "sha512" | "hmac_sha256",
  encodedArgs: number[][],
): VmValue {
  const result = invokeCrypto(bridge, operation, encodedArgs);
  if (!Array.isArray(result.bytes))
    throw new Error("crypto bridge omitted digest bytes");
  return bytesValue(result.bytes);
}

export function executeShaDigest(
  bridge: CryptoBridge | undefined,
  operation: "sha256" | "sha384" | "sha512",
  args: VmValue[],
): VmValue {
  return digestResult(bridge, operation, [byteArrayArg(args, 0)]);
}

export function executeHmacSha256(
  bridge: CryptoBridge | undefined,
  args: VmValue[],
): VmValue {
  return digestResult(bridge, "hmac_sha256", [
    byteArrayArg(args, 0),
    byteArrayArg(args, 1),
  ]);
}

export function executeConstantTimeEq(
  bridge: CryptoBridge | undefined,
  args: VmValue[],
): VmValue {
  const hexA = encodeFixedWidthHex(byteArrayArg(args, 0));
  const hexB = encodeFixedWidthHex(byteArrayArg(args, 1));
  const result = invokeCryptoRaw(
    bridge,
    `{"operation":"constant_time_eq","args_hex":["${hexA}","${hexB}"]}`,
  );
  if (typeof result.equal !== "boolean")
    throw new Error("crypto bridge returned a non-boolean comparison result");
  return { kind: "i64", value: result.equal ? 1n : 0n };
}

export { UNIT };

export function wallTimeMillis(): number {
  const now = Date.now();
  if (!Number.isSafeInteger(now) || now < 0 || now >= 2 ** 48)
    throw new Error("Host wall clock unavailable");
  return now;
}

export function entropy(length: number): Uint8Array {
  const data = new Uint8Array(length);
  // WebCrypto caps each draw at 65,536 bytes.
  for (let start = 0; start < length; start += 65536)
    globalThis.crypto.getRandomValues(data.subarray(start, start + 65536));
  return data;
}

export function uuid(version: 4 | 7): string {
  const data = entropy(16);
  if (version === 7) {
    let ms = wallTimeMillis();
    for (let i = 5; i >= 0; --i) {
      data[i] = ms % 256;
      ms = Math.floor(ms / 256);
    }
  }
  data[6] = (version << 4) | (data[6] & 15);
  data[8] = 128 | (data[8] & 63);
  const hex = encodeFixedWidthHex(Array.from(data));
  return [
    hex.slice(0, 8),
    hex.slice(8, 12),
    hex.slice(12, 16),
    hex.slice(16, 20),
    hex.slice(20),
  ].join("-");
}

export function authenticate(
  bridge: CryptoBridge | undefined,
  operation: string,
  args: VmValue[],
  errors: {
    jwtError?: number;
    jwtErrorDetail?: string;
    passwordErrorKind?: number;
    passwordErrorDetail?: string;
  },
): VmValue {
  const params = args.map((value) => {
    if (value.kind === "string") return value.value;
    if (value.kind === "i64") {
      if (
        value.value < BigInt(Number.MIN_SAFE_INTEGER) ||
        value.value > BigInt(Number.MAX_SAFE_INTEGER)
      ) {
        throw new RangeError("integer argument exceeds safe integer range");
      }
      return Number(value.value);
    }
    throw new TypeError("expected text or an integer");
  });
  const hashing =
    operation === "hew_password_hash" ||
    operation === "hew_password_hash_custom";
  let salt;
  if (hashing) {
    try {
      salt = Array.from(entropy(16));
    } catch (err) {
      errors.passwordErrorKind = 4;
      errors.passwordErrorDetail =
        err instanceof Error ? err.message : "host CSPRNG unavailable";
      return stringValue("");
    }
  }
  const { value, code, detail } = invokeCryptoRaw(
    bridge,
    JSON.stringify({ operation, params, salt }),
  );
  if (
    operation.startsWith("hew_jwt_") &&
    !operation.startsWith("hew_jwt_validate")
  ) {
    if (typeof code !== "number") throw new Error("missing JWT status");
    errors.jwtError = code;
    errors.jwtErrorDetail = typeof detail === "string" ? detail : "";
  } else if (operation.startsWith("hew_password_")) {
    errors.passwordErrorKind = typeof code === "number" ? code : 0;
    errors.passwordErrorDetail = typeof detail === "string" ? detail : "";
  }
  if (typeof value === "number") return { kind: "i64", value: BigInt(value) };
  if (typeof value === "string") return stringValue(value);
  throw new Error("invalid authentication result");
}
