import fs from "node:fs";
import process from "node:process";

/** Load either the browser bindings or Node's pre-initialized bindings. */
export async function loadNodeWasm(
  location = process.env.HEW_WASM_MODULE ??
    new URL("../../../hew-wasm/pkg/hew_wasm.js", import.meta.url).href,
): Promise<unknown> {
  const wasm = await import(location);
  if (typeof wasm.default === "function") {
    const resolved = import.meta.resolve(location);
    await wasm.default({
      module_or_path: fs.readFileSync(
        new URL(resolved.replace(/\.js$/, "_bg.wasm")),
      ),
    });
  }
  return wasm;
}
