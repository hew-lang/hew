import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";
import { loadNodeWasm } from "../../dist/interpreter/node-wasm.js";

const repoRoot = fileURLToPath(new URL("../../../", import.meta.url));

export async function loadTestWasm(context, { retainArtifacts = false } = {}) {
  if (process.env.HEW_WASM_MODULE) return loadNodeWasm();
  const reused = process.env.HEW_WASM_TEST_BINDINGS_DIR;
  if (reused) {
    return loadNodeWasm(
      pathToFileURL(path.resolve(reused, "hew_wasm.js")).href,
    );
  }

  const dir = fs.mkdtempSync(path.join(os.tmpdir(), "hew-wasm-"));
  context.after(() => {
    try {
      const destination =
        retainArtifacts && process.env.HEW_WASM_TEST_ARTIFACT_DIR;
      if (destination) {
        fs.mkdirSync(destination, { recursive: true });
        for (const file of [
          "hew_wasm.js",
          "hew_wasm_bg.wasm",
          "package.json",
        ]) {
          fs.copyFileSync(path.join(dir, file), path.join(destination, file));
        }
      }
    } finally {
      fs.rmSync(dir, { recursive: true, force: true });
    }
  });
  const args = [
    "build",
    path.join(repoRoot, "hew-wasm"),
    "--target",
    "nodejs",
    "--dev",
    "--out-dir",
    dir,
  ];
  const mode = process.env.HEW_WASM_PACK_MODE;
  if (mode) args.push("--mode", mode);
  const result = spawnSync("wasm-pack", args, {
    cwd: repoRoot,
    encoding: "utf8",
  });
  assert.ifError(result.error);
  assert.equal(result.status, 0, result.stderr || result.stdout);
  return loadNodeWasm(pathToFileURL(path.join(dir, "hew_wasm.js")).href);
}
