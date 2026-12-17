import type { RunOptions, UnicodeBridge, WasmBridgeOptions } from "./types.js";
import type { PackageV1 } from "./v1/package.js";
import { validPackage } from "./v1/package-validator.generated.js";
import { resolveExtern, resolveRuntime } from "./v1/shims.js";

export type { WasmBridgeOptions } from "./types.js";

interface WasmExports {
  executeCodec?: (request: string) => string;
  executeCalendar?: (request: string) => string;
  compileSandboxGlob?: RunOptions["globBridge"];
  compileSandboxRegex?: RunOptions["regexBridge"];
  charProperties?: (codepoint: number) => number;
  charToUpper?: (codepoint: number) => number;
  charToLower?: (codepoint: number) => number;
  charToTitle?: (codepoint: number) => number;
  stringToUpper?: (value: string) => string;
  stringToLower?: (value: string) => string;
  stringTrim?: (value: string) => string;
  executeCrypto?: (request: string) => string;
  executeUrl?: (request: string) => string;
  newSandboxProtobuf?: RunOptions["protobufBridge"];
  parseSandboxXml?: RunOptions["xmlBridge"];
  default?: WasmExports;
}

/**
 * Determine whether a v1 package requires any WASM host bridge by querying
 * `v1/shims.ts` (`resolveRuntime` / `resolveExtern`) directly as the single
 * authority instead of duplicating family/symbol allowlists.
 */
export function packageNeedsWasmBridges(pkg: unknown): boolean {
  try {
    if (!validPackage(pkg)) return false;
    const { actors, codecs, regex_patterns, runtime_families, externs } =
      pkg as PackageV1;
    return (
      !!codecs?.length ||
      !!regex_patterns?.length ||
      runtime_families.some((entry) => {
        const reg = resolveRuntime(entry, actors);
        return reg.kind === "ordinary" && Boolean(reg.bridge);
      }) ||
      externs.some((entry) => {
        const reg = resolveExtern(entry);
        return "bridge" in reg && Boolean(reg.bridge);
      })
    );
  } catch {
    // Untrusted JavaScript input can throw during property access. runBytecode
    // reports package errors through its structured validation path.
    return false;
  }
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
    typeof source?.charToTitle === "function" &&
    typeof source?.stringToUpper === "function" &&
    typeof source?.stringToLower === "function" &&
    typeof source?.stringTrim === "function"
  ) {
    return {
      charProperties: source.charProperties,
      charToUpper: source.charToUpper,
      charToLower: source.charToLower,
      charToTitle: source.charToTitle,
      stringToUpper: source.stringToUpper,
      stringToLower: source.stringToLower,
      stringTrim: source.stringTrim,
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
    globBridge: mod?.compileSandboxGlob ?? mod?.default?.compileSandboxGlob,
    protobufBridge: mod?.newSandboxProtobuf ?? mod?.default?.newSandboxProtobuf,
    xmlBridge: mod?.parseSandboxXml ?? mod?.default?.parseSandboxXml,
  };
}
