import { chargeAllocation, SLOT_BYTES } from "../allocation.js";
import type { RunOptions } from "../types.js";
import { expandGlob } from "./browser-glob.js";
import type { Pipes } from "./pipes.js";
import {
  stringValue,
  bytesValue,
  vectorItems,
  UNIT,
  type VmValue,
} from "../values.js";

/** Authority comes only from the embedding host, never from a path or cwd. */
export interface DirectoryRoots {
  read?: FileSystemDirectoryHandle;
  write?: FileSystemDirectoryHandle;
}

export type BrowserFileOwner = {
  access: "read" | "write";
  handle: FileSystemFileHandle | null;
  cursor: number;
  closed: boolean;
  tail: Promise<void>;
};
export type BrowserDirectoryOwner = {
  access: "read" | "write";
  handle: FileSystemDirectoryHandle | null;
  closed: boolean;
};
export type BrowserFsOwner = BrowserFileOwner | BrowserDirectoryOwner;
// std.fs reads these canonical tags for calls. A stream constructs the
// same checked variant directly, with zero in place of a host OS errno.
export const BROWSER_IO_KIND = {
  IoErrorMessage: 0,
  IoErrorNotFound: 1,
  IoErrorPermissionDenied: 2,
  IoErrorTimedOut: 4,
  IoErrorUnsupported: 6,
  IoErrorCancelled: 7,
} as const;
export interface BrowserIoError {
  role: keyof typeof BROWSER_IO_KIND;
  message: string;
}
export interface BrowserIoResult {
  value: VmValue;
  error: BrowserIoError | null;
}

export const DIRECTORY_OPERATIONS = {
  hew_file_read_bytes: { action: "wholeFile", access: "read", fromRoot: true },
  hew_file_write_bytes: {
    action: "wholeFile",
    access: "write",
    fromRoot: true,
  },
  hew_path_exists: { action: "exists", access: "read", fromRoot: true },
  hew_file_exists: { action: "exists", access: "read", fromRoot: true },
  hew_fs_is_dir: { action: "isDirectory", access: "read", fromRoot: true },
  hew_path_is_file: { action: "isFile", access: "read", fromRoot: true },
  hew_path_is_dir: { action: "isDirectory", access: "read", fromRoot: true },
  hew_glob: {
    action: "glob",
    access: "read",
    fromRoot: true,
    bridge: "globBridge",
  },
  hew_glob_is_valid: { action: "globValid", access: "read" },
  hew_glob_error: { action: "globError", access: "read" },
  hew_glob_error_kind: { action: "globErrorKind", access: "read" },
  hew_glob_count: { action: "globCount", access: "read" },
  hew_glob_get: { action: "globGet", access: "read" },
  hew_glob_free: { action: "globFree", access: "read" },
  hew_fs_mkdir_all: { action: "mkdirAll", access: "write", fromRoot: true },
  hew_file_delete: { action: "delete", access: "write", fromRoot: true },
  hew_dir_open_read: {
    release: "hew_dir_read_close",
    action: "root",
    access: "read",
  },
  hew_dir_open_write: {
    release: "hew_dir_write_close",
    action: "root",
    access: "write",
  },
  hew_dir_read_subdir: {
    release: "hew_dir_read_close",
    action: "subdir",
    access: "read",
  },
  hew_dir_write_subdir: {
    release: "hew_dir_write_close",
    action: "subdir",
    access: "write",
  },
  hew_dir_read_open_file: {
    release: "hew_file_read_close",
    action: "file",
    access: "read",
  },
  hew_dir_write_open_file: {
    release: "hew_file_write_close",
    action: "file",
    access: "write",
  },
  hew_dir_read_is_valid: { action: "valid", access: "read" },
  hew_dir_write_is_valid: { action: "valid", access: "write" },
  hew_file_read_is_valid: { action: "valid", access: "read" },
  hew_file_write_is_valid: { action: "valid", access: "write" },
  hew_dir_read_close: { action: "close", access: "read" },
  hew_dir_write_close: { action: "close", access: "write" },
  hew_file_read_close: { action: "close", access: "read" },
  hew_file_write_close: { action: "close", access: "write" },
} as const;
// Each path open has the same owner and close operation as its
// directory-relative counterpart. Only the source of the root differs.
const FILE_ACQUISITIONS = {
  StreamOpenFile: { action: "stream", access: "read", fromRoot: true },
  DirectoryOpenReadFile: DIRECTORY_OPERATIONS.hew_dir_read_open_file,
  DirectoryOpenWriteFile: DIRECTORY_OPERATIONS.hew_dir_write_open_file,
  FileOpenRead: {
    ...DIRECTORY_OPERATIONS.hew_dir_read_open_file,
    fromRoot: true,
  },
  FileOpenWrite: {
    ...DIRECTORY_OPERATIONS.hew_dir_write_open_file,
    fromRoot: true,
  },
} as const;
type FileAcquisition = keyof typeof FILE_ACQUISITIONS;
export type DirectoryOperation =
  | (typeof DIRECTORY_OPERATIONS)[keyof typeof DIRECTORY_OPERATIONS]
  | (typeof FILE_ACQUISITIONS)[FileAcquisition];

export function isFileAcquisition(
  operation: string,
): operation is FileAcquisition {
  return Object.hasOwn(FILE_ACQUISITIONS, operation);
}

export function fileAcquisition(operation: string) {
  return isFileAcquisition(operation)
    ? FILE_ACQUISITIONS[operation]
    : undefined;
}

export function requiresRoot(operation: DirectoryOperation): boolean {
  return operation.action === "root" || "fromRoot" in operation;
}

function transferFailure(access: "read" | "write"): VmValue {
  return access === "read" ? bytesValue([]) : { kind: "i64", value: -1n };
}

function ioRole(error: unknown): BrowserIoError["role"] {
  if (!(error instanceof DOMException)) return "IoErrorMessage";
  switch (error.name) {
    case "NotFoundError":
      return "IoErrorNotFound";
    case "NotAllowedError":
    case "SecurityError":
      return "IoErrorPermissionDenied";
    case "TimeoutError":
      return "IoErrorTimedOut";
    case "NotSupportedError":
      return "IoErrorUnsupported";
    case "AbortError":
      return "IoErrorCancelled";
    default:
      return "IoErrorMessage";
  }
}

export function errorOf(error: unknown): BrowserIoError {
  return {
    role: ioRole(error),
    message: error instanceof Error ? error.message : String(error),
  };
}

function pathOf(value: VmValue | undefined): string {
  if (value?.kind !== "string")
    throw new Error("directory operation requires a string path");
  const path = value.value;
  if (
    !path ||
    path.startsWith("/") ||
    path.includes("\\") ||
    path.includes("\0") ||
    /^[A-Za-z]:/.test(path)
  )
    throw new DOMException(
      "path must stay beneath the supplied directory",
      "NotAllowedError",
    );
  return path;
}
function ownerOf(
  value: VmValue | undefined,
  access: "read" | "write",
): BrowserFsOwner {
  if (
    value?.kind !== "host_resource" ||
    value.owner.closed ||
    !value.owner.handle ||
    value.owner.access !== access
  )
    throw new Error("closed or incompatible filesystem owner");
  return value.owner;
}

function checkActive(cancelled: () => boolean): void {
  if (cancelled()) throw new DOMException("operation cancelled", "AbortError");
}

/** Resolve actual entries in order. A child starts a new confinement boundary;
 * parent components never recover the parent's authority. FSA exposes no symlink
 * traversal primitive: each lookup stays beneath its concrete directory handle. */
async function directory(
  root: FileSystemDirectoryHandle,
  parts: string[],
  create = false,
  cancelled: () => boolean = () => false,
): Promise<FileSystemDirectoryHandle> {
  const stack = [root];
  for (const part of parts) {
    checkActive(cancelled);
    if (!part || part === ".") continue;
    if (part === "..") {
      if (stack.length === 1)
        throw new DOMException(
          "path escapes its directory owner",
          "NotAllowedError",
        );
      stack.pop();
    } else
      stack.push(
        await stack[stack.length - 1]!.getDirectoryHandle(part, { create }),
      );
  }
  return stack[stack.length - 1]!;
}

async function entryKind(
  root: FileSystemDirectoryHandle,
  path: string,
): Promise<"file" | "directory" | null> {
  const parts = path.split("/");
  const name = parts.pop();
  try {
    if (!name || name === "." || name === "..") {
      if (name) parts.push(name);
      await directory(root, parts);
      return "directory";
    }
    const parent = await directory(root, parts);
    try {
      await parent.getFileHandle(name);
      return "file";
    } catch (error) {
      if (
        !(error instanceof DOMException) ||
        error.name !== "TypeMismatchError"
      )
        throw error;
      await parent.getDirectoryHandle(name);
      return "directory";
    }
  } catch (error) {
    if (error instanceof DOMException && error.name === "NotFoundError")
      return null;
    throw error;
  }
}

async function fileAt(
  parent: FileSystemDirectoryHandle,
  parts: string[],
  create: boolean,
  cancelled: () => boolean = () => false,
): Promise<FileSystemFileHandle> {
  const name = parts.pop()!;
  if (!name || name === "." || name === "..")
    throw new Error("file path must name a regular file");
  const target = await directory(parent, parts, false, cancelled);
  checkActive(cancelled);
  return target.getFileHandle(name, { create });
}

export class BrowserDirectories {
  private nextGlob = 1n;
  private readonly globs = new Map<
    bigint,
    string[] | { kind: number; message: string }
  >();
  // The adapter retains its physical owner slots until selected release. This
  // also covers acquisition completed after a terminal VM failure, when its
  // source continuation must never run.
  private readonly owners = new Set<
    Extract<VmValue, { kind: "host_resource" }>
  >();

  retire(
    release: (value: Extract<VmValue, { kind: "host_resource" }>) => void,
  ): void {
    this.globs.clear();
    for (const value of this.owners) release(value);
  }

  /** OPFS has no symlink entries. Picker-backed filesystem link confinement is
   * not standardized, so this adapter refuses those handles before execution. */
  static async admission(
    roots: DirectoryRoots | undefined,
  ): Promise<string | null> {
    const supplied = [roots?.read, roots?.write].filter(
      (root): root is FileSystemDirectoryHandle => root !== undefined,
    );
    if (supplied.length === 0) return null;
    if (typeof navigator === "undefined" || !navigator.storage?.getDirectory)
      return "This host does not provide the browser origin-private filesystem.";
    try {
      const canonical = await navigator.storage.getDirectory();
      for (const root of supplied)
        if (
          root.kind !== "directory" ||
          (await canonical.resolve(root)) === null
        )
          return "Only supplied origin-private directory handles are supported; external picker directory confinement is unavailable.";
      return null;
    } catch (error) {
      return `Cannot validate supplied directory authority: ${errorOf(error).message}`;
    }
  }

  constructor(
    private readonly pipes: Pipes,
    private readonly roots: DirectoryRoots = {},
    private readonly compileGlob?: RunOptions["globBridge"],
  ) {}

  call(
    operation: Extract<DirectoryOperation, { action: "file" | "stream" }>,
    args: VmValue[],
    resource?: number | null,
    cancelled?: () => boolean,
  ): Promise<BrowserIoResult>;
  call(
    operation: DirectoryOperation,
    args: VmValue[],
    resource?: number | null,
    cancelled?: () => boolean,
  ): VmValue | Promise<BrowserIoResult>;
  call(
    operation: DirectoryOperation,
    args: VmValue[],
    resource?: number | null,
    cancelled: () => boolean = () => false,
  ): VmValue | Promise<BrowserIoResult> {
    switch (operation.action) {
      case "wholeFile":
        return this.transfer(operation.access, args, cancelled);
      case "exists":
      case "isFile":
      case "isDirectory":
      case "glob":
        return this.inspect(operation.action, args[0]);
      case "globValid":
      case "globError":
      case "globErrorKind":
      case "globGet":
      case "globCount":
      case "globFree": {
        const id = args[0];
        if (id?.kind !== "i64") throw new TypeError("expected a glob result");
        const result = this.globs.get(id.value);
        if (result == null) throw new Error("closed glob result");
        switch (operation.action) {
          case "globValid":
            return { kind: "bool", value: Array.isArray(result) };
          case "globError":
            return stringValue(Array.isArray(result) ? "" : result.message);
          case "globErrorKind":
            return {
              kind: "i64",
              value: BigInt(Array.isArray(result) ? 0 : result.kind),
            };
          case "globFree":
            this.globs.delete(id.value);
            return UNIT;
          case "globCount":
            return {
              kind: "i64",
              value: BigInt(Array.isArray(result) ? result.length : 0),
            };
          case "globGet": {
            const at = args[1];
            if (!Array.isArray(result) || at?.kind !== "i64")
              throw new TypeError("expected a glob index");
            return stringValue(result[Number(at.value)] ?? "");
          }
        }
      }
    }
    if (operation.action === "valid") {
      const value = args[0];
      return {
        kind: "bool",
        value:
          value?.kind === "host_resource" &&
          !value.owner.closed &&
          value.owner.handle !== null &&
          value.owner.access === operation.access,
      };
    }
    if (operation.action === "close") {
      const value = args[0];
      if (value?.kind !== "host_resource")
        throw new Error("close requires a filesystem owner");
      value.owner.closed = true;
      value.owner.handle = null;
      this.owners.delete(value);
      return UNIT;
    }
    if (operation.action === "mkdirAll" || operation.action === "delete")
      return this.changePath(operation.action, args[0], cancelled);
    if (resource == null)
      throw new Error(
        "filesystem acquisition has no compiler-selected owner slot",
      );
    return this.acquire(operation, args, resource, cancelled);
  }

  private async inspect(
    action: "exists" | "isFile" | "isDirectory" | "glob",
    path: VmValue | undefined,
  ): Promise<BrowserIoResult> {
    const root = this.roots.read!;
    let value: bigint;
    if (action === "glob") {
      value = this.nextGlob++;
      try {
        const pattern = pathOf(path);
        // Literal paths retain their original spelling on WASI and native.
        const matches = ["*", "?", "["].some((mark) => pattern.includes(mark))
          ? await expandGlob(root, pattern, this.compileGlob!)
          : (await entryKind(root, pattern))
            ? [pattern]
            : [];
        this.globs.set(value, matches);
      } catch (error) {
        const detail = errorOf(error);
        const kind =
          error instanceof DOMException
            ? error.name === "NotSupportedError"
              ? 3
              : 2
            : 1;
        this.globs.set(value, { kind, message: detail.message });
      }
    } else {
      // Metadata predicates return false for absent or unreadable entries.
      try {
        const kind = await entryKind(root, pathOf(path));
        const matches =
          action === "exists"
            ? kind !== null
            : kind === (action === "isFile" ? "file" : "directory");
        value = matches ? 1n : 0n;
      } catch {
        value = 0n;
      }
    }
    return { value: { kind: "i64", value }, error: null };
  }

  private async changePath(
    action: "mkdirAll" | "delete",
    path: VmValue | undefined,
    cancelled: () => boolean,
  ): Promise<BrowserIoResult> {
    try {
      const root = this.roots.write;
      if (!root)
        throw new DOMException("no write directory", "NotAllowedError");
      const parts = pathOf(path).split("/");
      if (action === "mkdirAll") {
        await directory(root, parts, true, cancelled);
      } else {
        // fs.delete removes a file only. Retain the typed handle throughout.
        const file = await fileAt(root, parts, false, cancelled);
        if (!("remove" in file) || typeof file.remove !== "function")
          throw new DOMException(
            "file removal unavailable",
            "NotSupportedError",
          );
        checkActive(cancelled);
        await file.remove();
      }
      return { value: { kind: "i64", value: 0n }, error: null };
    } catch (error) {
      return { value: { kind: "i64", value: -1n }, error: errorOf(error) };
    }
  }

  private async acquire(
    operation: DirectoryOperation,
    args: VmValue[],
    resource: number,
    cancelled: () => boolean,
  ): Promise<BrowserIoResult> {
    let owner = this.invalidOwner(operation);
    try {
      const direct = requiresRoot(operation);
      const path = pathOf(args[direct ? 0 : 1]);
      const parent = direct
        ? this.roots[operation.access]
        : ownerOf(args[0], operation.access).handle;
      if (!parent || parent.kind !== "directory")
        throw new DOMException(
          "no supplied directory authority",
          "NotAllowedError",
        );
      const parts = path.split("/");
      if (operation.action === "file" || operation.action === "stream") {
        const file = await fileAt(
          parent,
          parts,
          operation.access === "write",
          cancelled,
        );
        checkActive(cancelled);
        if (operation.action === "stream") {
          let cursor = 0;
          const value = this.pipes.fromSource(async () => {
            // Match FileReadStream. Keep at most the requested chunk in
            // memory and start no work for a losing select arm.
            const start = cursor;
            const snapshot = await file.getFile();
            const bytes = await snapshot
              .slice(start, start + 4096)
              .arrayBuffer();
            if (!bytes.byteLength) return null;
            return {
              value: bytesValue(new Uint8Array(bytes)),
              accept() {
                cursor = start + bytes.byteLength;
              },
            };
          });
          return { value, error: null };
        }
        if (operation.access === "write") {
          // Native open_write truncates before publishing the owner. FSA only
          // publishes writes on close, so close this truncation before resuming.
          const writer = await file.createWritable();
          try {
            checkActive(cancelled);
            await writer.close();
          } catch (error) {
            await writer.abort().catch(() => {});
            throw error;
          }
        }
        owner = {
          access: operation.access,
          handle: file,
          cursor: 0,
          closed: false,
          tail: Promise.resolve(),
        };
      } else owner.handle = await directory(parent, parts);
      return this.owned(resource, owner, null);
    } catch (error) {
      if (operation.action === "stream")
        return { value: this.pipes.fromSource(null), error: errorOf(error) };
      return this.owned(resource, owner, errorOf(error));
    }
  }

  private invalidOwner(operation: DirectoryOperation): BrowserFsOwner {
    const owner = { access: operation.access, handle: null, closed: false };
    return operation.action === "file"
      ? { ...owner, cursor: 0, tail: Promise.resolve() }
      : owner;
  }

  // NativeIo uses a raw ABI carrier and the stream error slot. A failed
  // acquisition still has the compiler-selected close slot and no live handle.
  failedIo(
    operation: "FileRead" | "FileWrite" | FileAcquisition,
    resource?: number | null,
  ): VmValue {
    if (operation === "FileRead") return transferFailure("read");
    if (operation === "FileWrite") return transferFailure("write");
    if (operation === "StreamOpenFile") return this.pipes.fromSource(null);
    return this.owned(
      resource!,
      this.invalidOwner(FILE_ACQUISITIONS[operation]),
      null,
    ).value;
  }

  private owned(
    resource: number,
    owner: BrowserFsOwner,
    error: BrowserIoError | null,
  ): BrowserIoResult {
    const value: Extract<VmValue, { kind: "host_resource" }> = {
      kind: "host_resource",
      resource,
      owner,
    };
    this.owners.add(value);
    return { value, error };
  }

  io(
    operation: "FileRead" | "FileWrite" | FileAcquisition,
    args: VmValue[],
    cancelled: () => boolean,
    resultResource?: number | null,
  ): Promise<BrowserIoResult> {
    const acquisition = fileAcquisition(operation);
    if (acquisition)
      return this.call(acquisition, args, resultResource, cancelled);
    const access = operation === "FileRead" ? "read" : "write";
    let owner: BrowserFileOwner;
    try {
      const selected = ownerOf(args[0], access);
      if (!("cursor" in selected))
        throw new Error("file operation requires a file owner");
      owner = selected;
    } catch (error) {
      return Promise.resolve({
        value: transferFailure(access),
        error: errorOf(error),
      });
    }
    const result = owner.tail.then(() =>
      this.transfer(access, args, cancelled, owner),
    );
    // Independent files progress independently; each cursor serializes its own
    // borrowed operations as the native file owner's lock does.
    owner.tail = result.then(() => {});
    return result;
  }

  // Whole-file offloads resolve the path once and have no persistent cursor.
  // A replacement is published only when the writable stream closes.
  private async transfer(
    access: "read" | "write",
    args: VmValue[],
    cancelled: () => boolean,
    owner?: BrowserFileOwner,
  ): Promise<BrowserIoResult> {
    const fallback = transferFailure(access);
    try {
      if (cancelled()) return { value: fallback, error: null };
      const handle = owner
        ? owner.handle
        : await fileAt(
            this.roots[access]!,
            pathOf(args[0]).split("/"),
            access === "write",
            cancelled,
          );
      checkActive(cancelled);
      if (!handle || owner?.closed) throw new Error("closed file owner");
      if (access === "read") {
        const file = await handle.getFile();
        if (cancelled()) return { value: fallback, error: null };
        const start = owner?.cursor ?? 0;
        const expectedBytes = Math.max(0, file.size - start);
        chargeAllocation(expectedBytes * SLOT_BYTES);
        const bytes = new Uint8Array(await file.slice(start).arrayBuffer());
        checkActive(cancelled);
        if (bytes.length > expectedBytes) {
          chargeAllocation((bytes.length - expectedBytes) * SLOT_BYTES);
        }
        if (owner) owner.cursor += bytes.length;
        return {
          value: bytesValue(bytes, true),
          error: null,
        };
      }
      const data = args[1];
      if (data?.kind !== "vector") throw new Error("file write requires bytes");
      const bytes = Uint8Array.from(vectorItems(data), (value) => {
        if (value.kind !== "i64")
          throw new Error("file write requires byte elements");
        return Number(value.value);
      });
      const writer = await handle.createWritable({
        keepExistingData: owner !== undefined,
      });
      try {
        if (cancelled()) {
          await writer.abort();
          return { value: fallback, error: null };
        }
        if (owner) await writer.seek(owner.cursor);
        checkActive(cancelled);
        await writer.write(bytes);
        if (cancelled()) {
          await writer.abort();
          return { value: fallback, error: null };
        }
        await writer.close();
      } catch (error) {
        await writer.abort().catch(() => {});
        throw error;
      }
      if (owner) owner.cursor += bytes.length;
      return { value: { kind: "i64", value: 0n }, error: null };
    } catch (error) {
      if (
        error instanceof Error &&
        "status" in error &&
        error.status === "budget_exhausted"
      ) {
        throw error;
      }
      return { value: fallback, error: errorOf(error) };
    }
  }
}
