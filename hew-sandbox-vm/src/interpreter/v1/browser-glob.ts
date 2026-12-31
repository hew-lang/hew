import type { RunOptions } from "../types.js";
type Compile = NonNullable<RunOptions["globBridge"]>;

const MAX_GLOB_SEGMENTS = 64;

// OPFS has directory handles, while the Rust glob iterator opens OS paths.
// Follow matching directories only, using the WASI matcher for each name.
// A repeated ** can reach the same directory through several prefixes.
export async function expandGlob(
  root: FileSystemDirectoryHandle,
  pattern: string,
  compile: Compile,
): Promise<string[]> {
  const parts = pattern.split("/").filter((part) => part && part !== ".");
  if (parts.includes("..")) throw new Error("glob cannot leave its directory");
  if (parts.length > MAX_GLOB_SEGMENTS)
    throw new Error("glob pattern exceeds maximum segment depth");
  if (!parts.length) return [pattern];
  const matches = new Set<string>();
  const visited = new Set<string>();
  const compiled: ReturnType<Compile>[] = [];
  const pending = [{ dir: root, prefix: "", index: 0 }];
  try {
    for (const part of parts) compiled.push(compile(part));
    while (pending.length) {
      const { dir, prefix, index } = pending.pop()!;
      const key = index + ":" + prefix;
      if (visited.has(key)) continue;
      visited.add(key);
      const recursive = parts[index] === "**";
      const last = index + 1 === parts.length;
      if (recursive && !last) pending.push({ dir, prefix, index: index + 1 });
      for await (const entry of dir.values()) {
        const name = prefix + entry.name;
        if (recursive) {
          if (entry.kind !== "directory") continue;
          pending.push({ dir: entry, prefix: name + "/", index });
        } else if (!compiled[index]!.matches(entry.name)) continue;
        if (last) {
          if (!pattern.endsWith("/") || entry.kind === "directory")
            matches.add(name);
        } else if (!recursive && entry.kind === "directory")
          pending.push({ dir: entry, prefix: name + "/", index: index + 1 });
      }
    }
  } finally {
    for (const item of compiled) item.free();
  }
  // Compare scalars, as in Rust's UTF-8 ordering. JS sorts UTF-16 units.
  return [...matches].sort((a, b) => {
    for (let i = 0; i < a.length && i < b.length; ) {
      const cpA = a.codePointAt(i)!;
      const cpB = b.codePointAt(i)!;
      const diff = cpA - cpB;
      if (diff) return diff;
      i += cpA > 0xffff ? 2 : 1;
    }
    return a.length - b.length;
  });
}
