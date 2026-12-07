import type { RunOptions, UnicodeBridge } from "./types.js";
import { resolveExtern, resolveRuntime } from "./v1/shims.js";

export type WasmBridgeOptions = Pick<
  RunOptions,
  | "codecBridge"
  | "calendarBridge"
  | "regexBridge"
  | "unicodeBridge"
  | "cryptoBridge"
  | "urlBridge"
>;

interface WasmExports {
  executeCodec?: (request: string) => string;
  executeCalendar?: (request: string) => string;
  compileSandboxRegex?: RunOptions["regexBridge"];
  charProperties?: (codepoint: number) => number;
  charToUpper?: (codepoint: number) => number;
  charToLower?: (codepoint: number) => number;
  charToTitle?: (codepoint: number) => number;
  executeCrypto?: (request: string) => string;
  executeUrl?: (request: string) => string;
  default?: WasmExports;
}

/**
 * Determine whether a v1 package requires any WASM host bridge by querying
 * `v1/shims.ts` (`resolveRuntime` / `resolveExtern`) directly as the single
 * authority instead of duplicating family/symbol allowlists.
 */
export function packageNeedsWasmBridges(pkg: unknown): boolean {
  if (typeof pkg !== "object" || pkg === null) return false;
  const candidate = pkg as {
    codecs?: unknown[];
    regex_patterns?: unknown[];
    runtime_families?: Array<{ family?: string; detail?: string }>;
    externs?: Array<{ symbol?: string; native_capability?: string | null }>;
  };
  if (Array.isArray(candidate.codecs) && candidate.codecs.length > 0)
    return true;
  if (
    Array.isArray(candidate.regex_patterns) &&
    candidate.regex_patterns.length > 0
  )
    return true;
  if (
    Array.isArray(candidate.runtime_families) &&
    candidate.runtime_families.some((entry) => {
      if (typeof entry?.family !== "string") return false;
      if (entry.family === "Encoding") return true;
      const reg = resolveRuntime(entry as Parameters<typeof resolveRuntime>[0]);
      return reg.kind === "ordinary" && Boolean(reg.bridge);
    })
  )
    return true;
  if (
    Array.isArray(candidate.externs) &&
    candidate.externs.some((entry) => {
      if (typeof entry?.symbol !== "string") return false;
      const reg = resolveExtern({
        symbol: entry.symbol,
        native_capability: entry.native_capability,
      });
      return reg.kind === "ordinary" && Boolean(reg.bridge);
    })
  )
    return true;
  return false;
}

export function extractUnicodeBridge(
  wasmModule: unknown,
): UnicodeBridge | undefined {
  const mod = wasmModule as WasmExports | undefined;
  const source = mod?.default && !mod.charProperties ? mod.default : mod;
  if (
    typeof source?.charProperties === "function" &&
    typeof source?.charToUpper === "function" &&
    typeof source?.charToLower === "function" &&
    typeof source?.charToTitle === "function"
  ) {
    return {
      charProperties: source.charProperties,
      charToUpper: source.charToUpper,
      charToLower: source.charToLower,
      charToTitle: source.charToTitle,
    };
  }
  return undefined;
}

export function bridgesFromWasmModule(wasmModule: unknown): WasmBridgeOptions {
  const mod = wasmModule as WasmExports | undefined;
  const codecBridge = mod?.executeCodec ?? mod?.default?.executeCodec;
  const calendarBridge = mod?.executeCalendar ?? mod?.default?.executeCalendar;
  const regexBridge =
    mod?.compileSandboxRegex ?? mod?.default?.compileSandboxRegex;
  const unicodeBridge = extractUnicodeBridge(wasmModule);
  const cryptoBridge = mod?.executeCrypto ?? mod?.default?.executeCrypto;
  const urlBridge = mod?.executeUrl ?? mod?.default?.executeUrl;
  return {
    codecBridge,
    calendarBridge,
    regexBridge,
    unicodeBridge,
    cryptoBridge,
    urlBridge,
  };
}
