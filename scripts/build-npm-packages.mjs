#!/usr/bin/env node
/**
 * Build all Hew npm packages and stage them under target/npm/<pkg>.
 *
 * Packages produced:
 *   target/npm/@hew-lang/wasm          ← hew-wasm crate (wasm-pack --target web)
 *   target/npm/@hew-lang/sandbox-vm    ← hew-sandbox-vm (tsc)
 *   target/npm/@hew-lang/browser-compiler ← hew-browser-compiler (wasm-pack --target web)
 *   target/npm/@hew-lang/wasm-host     ← hew-wasm-host (plain ESM)
 *
 * Environment:
 *   HEW_NPM_RUNTIME        — the release hew_runtime.wasm that the browser compiler ships
 *   NPM_WASM_PROFILE=dev   — use debug wasm-pack profile (fast local builds)
 *
 * Usage:
 *   node scripts/build-npm-packages.mjs
 */

import { execFileSync } from "node:child_process";
import { mkdirSync, readFileSync, writeFileSync, cpSync, rmSync } from "node:fs";
import { resolve, join } from "node:path";
import { fileURLToPath } from "node:url";

const REPO_ROOT = resolve(fileURLToPath(import.meta.url), "../..");
const STAGING_ROOT = resolve(REPO_ROOT, process.env.HEW_NPM_STAGE_ROOT ?? "target/npm/@hew-lang");

// Use the development Wasm profile for fast local iteration.
const wasmProfile = process.env.NPM_WASM_PROFILE === "dev" ? "dev" : "release";

/** Read the workspace Cargo.toml and extract the package version. */
function workspaceVersion() {
  const cargoToml = readFileSync(join(REPO_ROOT, "Cargo.toml"), "utf8");
  const m = cargoToml.match(/\[workspace\.package\][\s\S]*?\nversion\s*=\s*"([^"]+)"/);
  if (!m) throw new Error("Could not find [workspace.package].version in workspace Cargo.toml");
  return m[1];
}

function sourceIdentity() {
  const git = (args) => execFileSync("git", args, { cwd: REPO_ROOT, encoding: "utf8", stdio: ["ignore", "pipe", "ignore"] }).trim();
  const commit = git(["rev-parse", "HEAD"]);
  let tag;
  try { tag = git(["describe", "--tags", "--exact-match", "HEAD"]); }
  catch { /* Development commits need no release tag. */ }
  return { commit, ...(tag ? { tag } : {}), dirty: git(["status", "--porcelain", "--untracked-files=normal"]) !== "" };
}

function run(cmd, args, opts = {}) {
  console.log(`  $ ${cmd} ${args.join(" ")}`);
  execFileSync(cmd, args, { stdio: "inherit", cwd: REPO_ROOT, ...opts });
}

/**
 * Build a wasm-pack crate and stage the output as a properly-named package.
 *
 * wasm-pack sets the package name to `@<scope>/<crate-name>` (e.g.
 * `@hew-lang/hew-wasm`). We rename it to the canonical name and update
 * `publishConfig`. The registry is chosen at publish time, so npmjs and the
 * GitHub Packages mirror receive the same staged package.
 */
function buildWasmCrate({ crate, outName, version, source }) {
  const stagingDir = join(STAGING_ROOT, outName);

  console.log(`\n==> Building ${crate} (profile: ${wasmProfile}) → @hew-lang/${outName}`);

  const browser = crate === "hew-browser-compiler";
  // wasm-pack outputs to <crate>/pkg by default; use --out-dir to target our stage location.
  rmSync(stagingDir, { recursive: true, force: true });
  mkdirSync(stagingDir, { recursive: true });

  run(process.env.PYTHON || (process.platform === "win32" ? "python" : "python3"), [
    "scripts/build-wasm.py",
    crate,
    "--target", "web",
    "--scope", "hew-lang",
    "--mode", process.env.WASM_PACK_MODE ?? "normal",
    ...(browser ? ["--no-opt", "--no-pack"] : []),
    `--${wasmProfile}`,
    "--out-dir", stagingDir,
    "--out-name", browser ? "hew_browser_compiler" : outName.replace(/-/g, "_"),
  ]);

  // Patch package.json: rename, stamp version, set publishConfig.
  const pkgPath = join(stagingDir, "package.json");
  if (browser) {
    for (const file of ["package.json", "README.md"]) {
      cpSync(join(REPO_ROOT, crate, file), join(stagingDir, file));
    }
    // Compiled programs link against the runtime of the same release.
    cpSync(resolve(REPO_ROOT, process.env.HEW_NPM_RUNTIME), join(stagingDir, "hew_runtime.wasm"));
    cpSync(join(REPO_ROOT, "licenses/WASI-LIBC-LICENSES"), join(stagingDir, "WASI-LIBC-LICENSES"));
  }
  const pkg = JSON.parse(readFileSync(pkgPath, "utf8"));
  pkg.name = `@hew-lang/${outName}`;
  pkg.version = version;
  pkg.hewSource = source;
  pkg.publishConfig = { access: "public" };
  pkg.repository = {
    type: "git",
    url: "git+https://github.com/hew-lang/hew.git",
    directory: crate,
  };
  // Remove the .gitignore wasm-pack emits so `npm pack` captures all files.
  delete pkg[".gitignore"];
  writeFileSync(pkgPath, JSON.stringify(pkg, null, 2) + "\n");

  // Remove the wasm-pack .gitignore (it excludes .wasm from pack).
  const gitignorePath = join(stagingDir, ".gitignore");
  rmSync(gitignorePath, { force: true });

  console.log(`  ✓ staged @hew-lang/${outName}@${version}`);
  return stagingDir;
}

/**
 * Build hew-sandbox-vm via tsc and stage the dist output.
 */
function buildSandboxVm({ version, source }) {
  const vmDir = join(REPO_ROOT, "hew-sandbox-vm");
  const distDir = join(vmDir, "dist");
  const stagingDir = join(STAGING_ROOT, "sandbox-vm");

  console.log(`\n==> Building hew-sandbox-vm (tsc) → @hew-lang/sandbox-vm`);

  // Install deps if not present (idempotent).
  run("npm", ["ci", "--prefix", vmDir]);

  // Build TypeScript and run post-build validation via the package's own build
  // script (tsc + validate-sandbox-vm.mjs). Using `npm run build` ensures the
  // full build pipeline runs, including any future pre/post hooks.
  run("npm", ["run", "build", "--prefix", vmDir]);

  // Stage: copy dist output + a fresh package.json.
  rmSync(stagingDir, { recursive: true, force: true });
  mkdirSync(stagingDir, { recursive: true });

  cpSync(distDir, join(stagingDir, "dist"), { recursive: true });
  cpSync(join(vmDir, "cli"), join(stagingDir, "cli"), { recursive: true });

  // Copy README if present.
  const readmeSrc = join(vmDir, "README.md");
  try {
    cpSync(readmeSrc, join(stagingDir, "README.md"));
  } catch {
    // No README — that is fine.
  }

  // Build a clean package.json for the published package.
  const srcPkg = JSON.parse(readFileSync(join(vmDir, "package.json"), "utf8"));
  const publishPkg = {
    name: "@hew-lang/sandbox-vm",
    version,
    hewSource: source,
    description: srcPkg.description ?? "Deterministic TypeScript interpreter for the Hew educational sandbox",
    type: "module",
    main: "./dist/interpreter/index.js",
    types: "./dist/interpreter/index.d.ts",
    exports: {
      ".": {
        import: "./dist/interpreter/index.js",
        types: "./dist/interpreter/index.d.ts",
      },

    },
    files: ["dist/", "cli/"],
    dependencies: { "@hew-lang/wasm": version },
    keywords: srcPkg.keywords ?? ["hew", "sandbox", "interpreter", "wasm"],
    license: "MIT OR Apache-2.0",
    repository: {
      type: "git",
      url: "git+https://github.com/hew-lang/hew.git",
      directory: "hew-sandbox-vm",
    },
    publishConfig: { access: "public" },
  };
  writeFileSync(
    join(stagingDir, "package.json"),
    JSON.stringify(publishPkg, null, 2) + "\n"
  );

  console.log(`  ✓ staged @hew-lang/sandbox-vm@${version}`);
  return stagingDir;
}

/**
 * Validate hew-wasm-host and stage its plain-ESM runtime and CLI entry points.
 */
function buildWasmHost({ version, source }) {
  const hostDir = join(REPO_ROOT, "hew-wasm-host");
  const stagingDir = join(STAGING_ROOT, "wasm-host");

  console.log(`\n==> Staging hew-wasm-host → @hew-lang/wasm-host`);

  // Run the dependency-free unit and brotli-budget suite before staging.
  run(process.execPath, ["--test", "test/wasi.test.mjs"], { cwd: hostDir });

  rmSync(stagingDir, { recursive: true, force: true });
  mkdirSync(stagingDir, { recursive: true });

  cpSync(join(hostDir, "src"), join(stagingDir, "src"), { recursive: true });
  cpSync(join(hostDir, "bin"), join(stagingDir, "bin"), { recursive: true });

  const readmeSrc = join(hostDir, "README.md");
  try {
    cpSync(readmeSrc, join(stagingDir, "README.md"));
  } catch {
    // No README — that is fine.
  }

  const srcPkg = JSON.parse(readFileSync(join(hostDir, "package.json"), "utf8"));
  const publishPkg = {
    name: "@hew-lang/wasm-host",
    version,
    hewSource: source,
    description:
      srcPkg.description ??
      "Runs compiled Hew programs in browsers, WebViews and Node against the shared Hew runtime module",
    type: "module",
    exports: srcPkg.exports,
    bin: srcPkg.bin,
    files: ["bin/", "src/"],
    keywords: srcPkg.keywords ?? ["hew", "wasi", "webassembly"],
    license: srcPkg.license ?? "MIT OR Apache-2.0",
    repository: srcPkg.repository ?? {
      type: "git",
      url: "git+https://github.com/hew-lang/hew.git",
      directory: "hew-wasm-host",
    },
    engines: srcPkg.engines ?? { node: ">=20" },
    publishConfig: { access: "public" },
  };
  writeFileSync(
    join(stagingDir, "package.json"),
    JSON.stringify(publishPkg, null, 2) + "\n"
  );

  console.log(`  ✓ staged @hew-lang/wasm-host@${version}`);
  return stagingDir;
}

function stageNotices(directory) {
  const manifest = join(directory, "package.json");
  const pkg = JSON.parse(readFileSync(manifest, "utf8"));
  for (const name of ["LICENSE-APACHE", "LICENSE-MIT", "NOTICE", "THIRD-PARTY-LICENSES"]) {
    cpSync(join(REPO_ROOT, name), join(directory, name));
    if (!pkg.files.includes(name)) pkg.files.push(name);
  }
  writeFileSync(manifest, JSON.stringify(pkg, null, 2) + "\n");
}

async function main() {
  const version = workspaceVersion();
  const source = sourceIdentity();
  console.log(`Building Hew npm packages at version ${version} (wasm profile: ${wasmProfile})`);

  mkdirSync(STAGING_ROOT, { recursive: true });

  stageNotices(buildWasmCrate({ crate: "hew-wasm", outName: "wasm", version, source }));
  stageNotices(buildWasmCrate({ crate: "hew-browser-compiler", outName: "browser-compiler", version, source }));
  stageNotices(buildSandboxVm({ version, source }));
  stageNotices(buildWasmHost({ version, source }));
  if (JSON.stringify(sourceIdentity()) !== JSON.stringify(source)) {
    throw new Error("Source checkout changed while building npm packages.");
  }

  console.log(`\nAll packages staged under ${STAGING_ROOT}`);
  console.log(`  @hew-lang/wasm@${version}`);
  console.log(`  @hew-lang/browser-compiler@${version}`);
  console.log(`  @hew-lang/sandbox-vm@${version}`);
  console.log(`  @hew-lang/wasm-host@${version}`);
  console.log(`\nTo verify: npm pack --dry-run  in each staged directory.`);
}

main().catch((e) => {
  console.error(e);
  process.exit(1);
});
