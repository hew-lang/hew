import { createRequire } from "node:module";
import { globSync } from "node:fs";
import { resolve } from "node:path";
export const host = new URL("../../hew-wasm-host/", import.meta.url);
export const { chromium } = createRequire(host)("playwright");
export function browserAssets(runtimePath) {
  const pkg = resolve(
    process.env.CARGO_TARGET_DIR ?? "target",
    "browser-compiler",
  );
  const assets = new Map([["/runtime.wasm", resolve(runtimePath)]]);
  for (const name of ["worker.js", "index.js", "wasi.js", "net.js", "stack.js"])
    assets.set("/" + name, new URL("src/" + name, host));
  for (const name of [
    "hew_browser_compiler.js",
    "hew_browser_compiler_bg.wasm",
  ])
    assets.set("/" + name, resolve(pkg, name));
  for (const path of globSync("snippets/**/*.js", { cwd: pkg }))
    assets.set("/" + path.replaceAll("\\", "/"), resolve(pkg, path));
  return assets;
}
