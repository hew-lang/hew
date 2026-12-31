// WASI preview1 for one Hew program: in-memory files, a stdin buffer, virtual
// monotonic time and either seeded deterministic mode or explicit live host
// wall-clock/CSPRNG execution (`live: true`).

const OK = 0;
const EBADF = 8;
const EEXIST = 20;
const EFAULT = 21;
const EFBIG = 22;
const EINVAL = 28;
const EISDIR = 31;
const ENOENT = 44;
const ENOSYS = 52;
const ENOTDIR = 54;
const ENOTEMPTY = 55;
const ESPIPE = 70;
const ENOTCAPABLE = 76;

const CHARACTER_DEVICE = 2;
const DIRECTORY = 3;
const REGULAR_FILE = 4;

const O_CREAT = 1;
const O_DIRECTORY = 2;
const O_EXCL = 4;
const O_TRUNC = 8;
const FD_APPEND = 1;

const CLOCK_REALTIME = 0;
const CLOCK_MONOTONIC = 1;

const SUB_CLOCK = 0;
const SUB_FD_READ = 1;
const SUB_FD_WRITE = 2;

const RIGHT_FD_READ = 1n << 1n;
const RIGHT_FD_SEEK = 1n << 2n;
const RIGHT_FD_FDSTAT_SET_FLAGS = 1n << 3n;
const RIGHT_FD_SYNC = 1n << 4n;
const RIGHT_FD_TELL = 1n << 5n;
const RIGHT_FD_WRITE = 1n << 6n;
const RIGHT_PATH_CREATE_DIRECTORY = 1n << 9n;
const RIGHT_PATH_CREATE_FILE = 1n << 10n;
const RIGHT_PATH_OPEN = 1n << 13n;
const RIGHT_FD_READDIR = 1n << 14n;
const RIGHT_PATH_RENAME_SOURCE = 1n << 16n;
const RIGHT_PATH_RENAME_TARGET = 1n << 17n;
const RIGHT_PATH_FILESTAT_GET = 1n << 18n;
const RIGHT_PATH_FILESTAT_SET_SIZE = 1n << 19n;
const RIGHT_FD_FILESTAT_GET = 1n << 21n;
const RIGHT_PATH_UNLINK_FILE = 1n << 26n;
const RIGHT_POLL_FD_READWRITE = 1n << 27n;
const ALL_RIGHTS = 0x1fffffffn;
// Retain SEEK/TELL on stdio so wasi-libc `isatty()` stays false (non-TTY buffer).
const STDIO_BASE =
  RIGHT_FD_SEEK |
  RIGHT_FD_TELL |
  RIGHT_FD_FILESTAT_GET |
  RIGHT_POLL_FD_READWRITE;
const STDIO_IN_RIGHTS = STDIO_BASE | RIGHT_FD_READ;
const STDIO_OUT_RIGHTS = STDIO_BASE | RIGHT_FD_WRITE;

const EPOCH_NS = 1_700_000_000_000_000_000n;
const READ_TICK_NS = 1_000n;
const MAX_FILE_BYTES = 256 * 1024 * 1024;
const DEFAULT_MAX_FS_BYTES = 256 * 1024 * 1024;
const CRYPTO_CHUNK = 65536;

// Standard wasi_snapshot_preview1 syscalls not implemented by this in-memory
// host; each checks the deadline and returns ENOSYS, while unknown imports
// remain absent so instantiation fails closed.
const UNIMPLEMENTED_SYSCALLS = [
  "fd_advise",
  "fd_allocate",
  "fd_datasync",
  "fd_fdstat_set_rights",
  "fd_filestat_set_size",
  "fd_filestat_set_times",
  "fd_pread",
  "fd_pwrite",
  "fd_renumber",
  "fd_tell",
  "path_filestat_set_times",
  "path_link",
  "path_readlink",
  "path_remove_directory",
  "path_symlink",
  "proc_raise",
  "sock_accept",
  "sock_recv",
  "sock_send",
  "sock_shutdown",
];

export class Exit extends Error {
  constructor(code) {
    super(`exit ${code}`);
    this.code = code;
  }
}

export class BudgetExceeded extends Error {
  constructor(what) {
    super(`${what} budget exceeded`);
    this.what = what;
  }
}

const encoder = new TextEncoder();
const bytesOf = (value) =>
  typeof value === "string" ? encoder.encode(value) : new Uint8Array(value);

function flatten(node, prefix = "", out = {}) {
  for (const [name, child] of node.entries) {
    const path = prefix + name;
    if (child.type === DIRECTORY) flatten(child, `${path}/`, out);
    else {
      Object.defineProperty(out, path, {
        value: child.data.slice(0, child.size),
        enumerable: true,
        writable: true,
        configurable: true,
      });
    }
  }
  return out;
}

export function createWasi(options = {}) {
  const live = options.live === true;
  if (live && options.seed !== undefined) {
    throw new TypeError(
      "live execution cannot be combined with a deterministic seed",
    );
  }
  if (live && typeof globalThis.crypto?.getRandomValues !== "function") {
    throw new Error("live execution requires Web Crypto getRandomValues");
  }
  const {
    args = ["main"],
    env = {},
    seed = 1,
    stdout = () => {},
    stderr = () => {},
    deadline = Infinity,
    maxOutputBytes = Infinity,
    maxFsBytes = DEFAULT_MAX_FS_BYTES,
  } = options;
  if (typeof deadline !== "number" || Number.isNaN(deadline) || deadline < 0) {
    throw new RangeError("deadline must be a non-negative number");
  }
  if (
    typeof maxOutputBytes !== "number" ||
    Number.isNaN(maxOutputBytes) ||
    maxOutputBytes < 0
  ) {
    throw new RangeError("maxOutputBytes must be a non-negative number");
  }
  if (
    typeof maxFsBytes !== "number" ||
    Number.isNaN(maxFsBytes) ||
    maxFsBytes < 0
  ) {
    throw new RangeError("maxFsBytes must be a non-negative number");
  }

  let nextInode = 1n;
  let fsBytes = 0;
  const ensureCapacity = (node, size) => {
    if (size > MAX_FILE_BYTES) return false;
    if (size <= node.data.length) return true;
    const maxForNode = node.data.length + (maxFsBytes - fsBytes);
    if (size > maxForNode) return false;
    const nextCap = Math.min(
      MAX_FILE_BYTES,
      maxForNode,
      Math.max(size, node.data.length * 2, 64),
    );
    const grown = new Uint8Array(nextCap);
    grown.set(node.data.subarray(0, node.size));
    fsBytes += nextCap - node.data.length;
    node.data = grown;
    return true;
  };
  const releaseNode = (node) => {
    if (node?.type === REGULAR_FILE && --node.refs === 0) {
      fsBytes -= node.data.length;
      node.data = new Uint8Array(0);
      node.size = 0;
    }
  };
  const dir = (mtime = EPOCH_NS, parent = null) => ({
    type: DIRECTORY,
    ino: nextInode++,
    entries: new Map(),
    mtime,
    parent,
  });
  const file = (data, mtime = EPOCH_NS) => {
    if (fsBytes + data.length > maxFsBytes) throw new BudgetExceeded("fs");
    fsBytes += data.length;
    return {
      type: REGULAR_FILE,
      ino: nextInode++,
      data,
      size: data.length,
      mtime,
      refs: 1,
    };
  };

  function tree(files) {
    const root = dir();
    for (const [rawPath, contents] of Object.entries(files)) {
      if (
        !rawPath ||
        rawPath.startsWith("/") ||
        rawPath.endsWith("/") ||
        rawPath.includes("\0")
      ) {
        throw new RangeError(`invalid file path: ${JSON.stringify(rawPath)}`);
      }
      const parts = rawPath.split("/").filter((p) => p && p !== ".");
      if (!parts.length || parts.includes("..")) {
        throw new RangeError(`invalid file path: ${JSON.stringify(rawPath)}`);
      }
      let node = root;
      for (const part of parts.slice(0, -1)) {
        const existing = node.entries.get(part);
        if (existing) {
          if (existing.type !== DIRECTORY) {
            throw new RangeError(`file conflicts with directory: ${part}`);
          }
          node = existing;
        } else {
          const next = dir(EPOCH_NS, node);
          node.entries.set(part, next);
          node = next;
        }
      }
      const leaf = parts.at(-1);
      if (node.entries.get(leaf)?.type === DIRECTORY) {
        throw new RangeError(`directory conflicts with file: ${leaf}`);
      }
      node.entries.set(leaf, file(bytesOf(contents)));
    }
    return root;
  }

  const stdin = bytesOf(options.stdin ?? new Uint8Array(0));
  const root = options.files ? tree(options.files) : null;

  let memory = null;
  const view = () => new DataView(memory.buffer);
  const bytes = () => new Uint8Array(memory.buffer);
  const text = (ptr, len) =>
    new TextDecoder().decode(bytes().subarray(ptr, ptr + len));

  let monotonicNs = 0n;
  let realtimeNs = EPOCH_NS;
  const currentRealtime = () =>
    live ? BigInt(Date.now()) * 1_000_000n : realtimeNs;
  const readClock = (id) => {
    if (id === CLOCK_REALTIME) {
      if (live) return currentRealtime();
      realtimeNs += READ_TICK_NS;
      return realtimeNs;
    }
    if (id === CLOCK_MONOTONIC) {
      monotonicNs += READ_TICK_NS;
      return monotonicNs;
    }
    return null;
  };
  const peekClock = (id) =>
    id === CLOCK_REALTIME
      ? currentRealtime()
      : id === CLOCK_MONOTONIC
        ? monotonicNs
        : null;

  let rng = BigInt.asUintN(64, BigInt(seed)) || 1n;
  let stdinPos = 0;
  let written = 0;

  const fds = [
    { stdio: 0, rights: STDIO_IN_RIGHTS, rightsInheriting: 0n },
    { stdio: 1, rights: STDIO_OUT_RIGHTS, rightsInheriting: 0n },
    { stdio: 2, rights: STDIO_OUT_RIGHTS, rightsInheriting: 0n },
  ];
  const freeFds = [];
  if (root) {
    fds.push({
      node: root,
      preopen: ".",
      rights: ALL_RIGHTS,
      rightsInheriting: ALL_RIGHTS,
    });
  }
  const allocFd = (entry) => {
    if (freeFds.length) {
      const fd = freeFds.pop();
      fds[fd] = entry;
      return fd;
    }
    fds.push(entry);
    return fds.length - 1;
  };

  const checkDeadline = () => {
    if (performance.now() > deadline) throw new BudgetExceeded("time");
  };

  const envList = Object.entries(env).map(([k, v]) => `${k}=${v}`);
  const putStrings = (list, ptrs, buf) => {
    const d = view();
    for (const s of list) {
      d.setUint32(ptrs, buf, true);
      ptrs += 4;
      const b = encoder.encode(`${s}\0`);
      bytes().set(b, buf);
      buf += b.length;
    }
    return OK;
  };
  const putSizes = (list, countPtr, sizePtr) => {
    const d = view();
    d.setUint32(countPtr, list.length, true);
    d.setUint32(
      sizePtr,
      list.reduce((n, s) => n + encoder.encode(s).length + 1, 0),
      true,
    );
    return OK;
  };

  const iovecs = (ptr, count) => {
    const d = view();
    const out = [];
    for (let i = 0; i < count; i++) {
      out.push([
        d.getUint32(ptr + i * 8, true),
        d.getUint32(ptr + i * 8 + 4, true),
      ]);
    }
    return out;
  };

  const resolve = (fd, path, requiredRight = 0n) => {
    const base = fds[fd];
    if (!base) return [EBADF];
    if (!base.node || base.node.type !== DIRECTORY) return [ENOTDIR];
    if (requiredRight && (base.rights & requiredRight) === 0n) {
      return [ENOTCAPABLE];
    }
    if (!path) return [ENOENT];
    if (path.includes("\0")) return [EINVAL];
    if (path.startsWith("/")) return [ENOTCAPABLE];
    const mustBeDir = path.endsWith("/");
    const rawParts = path.split("/").filter(Boolean);
    const stack = [base.node];
    for (let i = 0; i < rawParts.length - 1; i++) {
      const part = rawParts[i];
      if (part === ".") continue;
      if (part === "..") {
        if (stack.length === 1) return [ENOTCAPABLE];
        stack.pop();
        continue;
      }
      const next = stack.at(-1).entries.get(part);
      if (!next) return [ENOENT];
      if (next.type !== DIRECTORY) return [ENOTDIR];
      stack.push(next);
    }
    const last = rawParts.at(-1);
    if (last === undefined || last === ".") {
      return [OK, null, null, stack.at(-1), true];
    }
    if (last === "..") {
      if (stack.length === 1) return [ENOTCAPABLE];
      stack.pop();
      return [OK, null, null, stack.at(-1), true];
    }
    const parent = stack.at(-1);
    const existing = parent.entries.get(last);
    if (existing && mustBeDir && existing.type !== DIRECTORY) return [ENOTDIR];
    return [OK, parent, last, existing, mustBeDir];
  };

  const putFilestat = (ptr, node) => {
    const d = view();
    d.setBigUint64(ptr, 0n, true);
    d.setBigUint64(ptr + 8, node ? node.ino : 0n, true);
    d.setUint8(ptr + 16, node ? node.type : CHARACTER_DEVICE);
    d.setBigUint64(ptr + 24, 1n, true);
    d.setBigUint64(
      ptr + 32,
      BigInt(node?.type === REGULAR_FILE ? node.size : 0),
      true,
    );
    const t = node ? node.mtime : 0n;
    d.setBigUint64(ptr + 40, t, true);
    d.setBigUint64(ptr + 48, t, true);
    d.setBigUint64(ptr + 56, t, true);
  };

  const emit = (sink, chunk) => {
    written += chunk.length;
    if (written > maxOutputBytes) throw new BudgetExceeded("output");
    sink(chunk);
  };

  const imports = {
    args_get: (p, b) => putStrings(args, p, b),
    args_sizes_get: (c, s) => putSizes(args, c, s),
    environ_get: (p, b) => putStrings(envList, p, b),
    environ_sizes_get: (c, s) => putSizes(envList, c, s),

    clock_res_get: (id, ptr) => {
      if (id !== CLOCK_REALTIME && id !== CLOCK_MONOTONIC) return EINVAL;
      view().setBigUint64(
        ptr,
        id === CLOCK_REALTIME && live ? 1_000_000n : READ_TICK_NS,
        true,
      );
      return OK;
    },
    clock_time_get: (id, _precision, ptr) => {
      const t = readClock(id);
      if (t === null) return EINVAL;
      view().setBigUint64(ptr, t, true);
      return OK;
    },

    fd_write: (fd, iovs, count, writtenPtr) => {
      const entry = fds[fd];
      if (!entry || entry.stdio === 0) return EBADF;
      if ((entry.rights & RIGHT_FD_WRITE) === 0n) return ENOTCAPABLE;
      const mem = bytes();
      if (
        iovs < 0 ||
        count < 0 ||
        iovs + count * 8 > mem.length ||
        writtenPtr < 0 ||
        writtenPtr + 4 > mem.length
      ) {
        return EFAULT;
      }
      const vecs = iovecs(iovs, count);
      for (const [ptr, len] of vecs) {
        checkDeadline();
        if (ptr + len > mem.length) return EFAULT;
      }
      let total = 0;
      for (const [ptr, len] of vecs) {
        checkDeadline();
        if (entry.stdio === 1 || entry.stdio === 2) {
          if (written + len > maxOutputBytes)
            throw new BudgetExceeded("output");
          const chunk = mem.slice(ptr, ptr + len);
          total += len;
          emit(entry.stdio === 1 ? stdout : stderr, chunk);
        } else {
          const node = entry.node;
          if (node.type !== REGULAR_FILE) return EISDIR;
          if (entry.append) entry.pos = node.size;
          if (len === 0) continue;
          if (!ensureCapacity(node, entry.pos + len)) return EFBIG;
          if (entry.pos > node.size) {
            node.data.fill(0, node.size, Math.min(entry.pos, node.data.length));
          }
          node.data.set(mem.subarray(ptr, ptr + len), entry.pos);
          entry.pos += len;
          node.size = Math.max(node.size, entry.pos);
          node.mtime = currentRealtime();
          total += len;
        }
      }
      view().setUint32(writtenPtr, total, true);
      return OK;
    },
    fd_read: (fd, iovs, count, readPtr) => {
      const entry = fds[fd];
      if (!entry || entry.stdio === 1 || entry.stdio === 2) return EBADF;
      if ((entry.rights & RIGHT_FD_READ) === 0n) return ENOTCAPABLE;
      const mem = bytes();
      if (
        iovs < 0 ||
        count < 0 ||
        iovs + count * 8 > mem.length ||
        readPtr < 0 ||
        readPtr + 4 > mem.length
      ) {
        return EFAULT;
      }
      const vecs = iovecs(iovs, count);
      for (const [ptr, len] of vecs) {
        checkDeadline();
        if (ptr + len > mem.length) return EFAULT;
      }
      let total = 0;
      for (const [ptr, len] of vecs) {
        checkDeadline();
        let chunk;
        if (entry.stdio === 0) {
          chunk = stdin.subarray(stdinPos, stdinPos + len);
          stdinPos += chunk.length;
        } else {
          const node = entry.node;
          if (node.type !== REGULAR_FILE) return EISDIR;
          chunk =
            entry.pos >= node.size
              ? new Uint8Array(0)
              : node.data.subarray(
                  entry.pos,
                  Math.min(node.size, entry.pos + len),
                );
          entry.pos += chunk.length;
        }
        mem.set(chunk, ptr);
        total += chunk.length;
        if (chunk.length < len) break;
      }
      view().setUint32(readPtr, total, true);
      return OK;
    },
    fd_seek: (fd, offset, whence, resultPtr) => {
      const entry = fds[fd];
      if (!entry) return EBADF;
      if (!entry.node || entry.node.type !== REGULAR_FILE) return ESPIPE;
      const need =
        whence === 1 && offset === 0n ? RIGHT_FD_TELL : RIGHT_FD_SEEK;
      if ((entry.rights & need) === 0n) return ENOTCAPABLE;
      const base = [0, entry.pos, entry.node.size][whence];
      if (base === undefined) return EINVAL;
      const pos = BigInt(base) + offset;
      if (pos < 0n) return EINVAL;
      if (pos > BigInt(Number.MAX_SAFE_INTEGER)) return EFBIG;
      entry.pos = Number(pos);
      view().setBigUint64(resultPtr, pos, true);
      return OK;
    },
    fd_close: (fd) => {
      const entry = fds[fd];
      if (!entry || fd < 3) return EBADF;
      releaseNode(entry.node);
      fds[fd] = undefined;
      freeFds.push(fd);
      return OK;
    },
    fd_sync: (fd) => {
      const entry = fds[fd];
      if (!entry) return EBADF;
      if ((entry.rights & RIGHT_FD_SYNC) === 0n) return ENOTCAPABLE;
      return OK;
    },
    fd_fdstat_get: (fd, ptr) => {
      const entry = fds[fd];
      if (!entry) return EBADF;
      const d = view();
      d.setUint8(ptr, entry.node ? entry.node.type : CHARACTER_DEVICE);
      d.setUint16(ptr + 2, entry.append ? FD_APPEND : 0, true);
      d.setBigUint64(ptr + 8, entry.rights, true);
      d.setBigUint64(ptr + 16, entry.rightsInheriting, true);
      return OK;
    },
    fd_fdstat_set_flags: (fd, flags) => {
      const entry = fds[fd];
      if (!entry) return EBADF;
      if ((entry.rights & RIGHT_FD_FDSTAT_SET_FLAGS) === 0n) return ENOTCAPABLE;
      entry.append = Boolean(flags & FD_APPEND);
      return OK;
    },
    fd_filestat_get: (fd, ptr) => {
      const entry = fds[fd];
      if (!entry) return EBADF;
      if ((entry.rights & RIGHT_FD_FILESTAT_GET) === 0n) return ENOTCAPABLE;
      putFilestat(ptr, entry.node);
      return OK;
    },
    fd_prestat_get: (fd, ptr) => {
      const entry = fds[fd];
      if (!entry?.preopen) return EBADF;
      view().setUint8(ptr, 0);
      view().setUint32(ptr + 4, encoder.encode(entry.preopen).length, true);
      return OK;
    },
    fd_prestat_dir_name: (fd, ptr, len) => {
      const entry = fds[fd];
      if (!entry?.preopen) return EBADF;
      bytes().set(encoder.encode(entry.preopen).subarray(0, len), ptr);
      return OK;
    },
    fd_readdir: (fd, buf, len, cookie, usedPtr) => {
      const entry = fds[fd];
      if (!entry) return EBADF;
      if (entry.node?.type !== DIRECTORY) return ENOTDIR;
      if ((entry.rights & RIGHT_FD_READDIR) === 0n) return ENOTCAPABLE;
      const listing = [
        [".", entry.node],
        ["..", entry.node],
        ...[...entry.node.entries].sort(([a], [b]) =>
          a < b ? -1 : a > b ? 1 : 0,
        ),
      ];
      const d = view();
      let used = 0;
      for (let i = Number(cookie); i < listing.length && used < len; i++) {
        checkDeadline();
        const [name, node] = listing[i];
        const nameBytes = encoder.encode(name);
        const record = new Uint8Array(24 + nameBytes.length);
        const rv = new DataView(record.buffer);
        rv.setBigUint64(0, BigInt(i + 1), true);
        rv.setBigUint64(8, node.ino, true);
        rv.setUint32(16, nameBytes.length, true);
        rv.setUint8(20, node.type);
        record.set(nameBytes, 24);
        const take = Math.min(record.length, len - used);
        bytes().set(record.subarray(0, take), buf + used);
        used += take;
      }
      d.setUint32(usedPtr, used, true);
      return OK;
    },

    path_open: (
      fd,
      _lookup,
      pathPtr,
      pathLen,
      oflags,
      rightsBase,
      rightsInheriting,
      fdflags,
      fdPtr,
    ) => {
      const [err, parent, name, existing, mustBeDir] = resolve(
        fd,
        text(pathPtr, pathLen),
        RIGHT_PATH_OPEN,
      );
      if (err) return err;
      const base = fds[fd];
      if (
        (rightsBase & ~base.rightsInheriting) !== 0n ||
        (rightsInheriting & ~base.rightsInheriting) !== 0n
      ) {
        return ENOTCAPABLE;
      }
      if (oflags & O_CREAT && (base.rights & RIGHT_PATH_CREATE_FILE) === 0n) {
        return ENOTCAPABLE;
      }
      if (
        oflags & O_TRUNC &&
        (base.rights & RIGHT_PATH_FILESTAT_SET_SIZE) === 0n
      ) {
        return ENOTCAPABLE;
      }
      let node = existing;
      if (node) {
        if (oflags & O_CREAT && oflags & O_EXCL) return EEXIST;
        if (oflags & O_DIRECTORY && node.type !== DIRECTORY) return ENOTDIR;
        if (oflags & O_TRUNC) {
          if (node.type === DIRECTORY) return EISDIR;
          if ((rightsBase & RIGHT_FD_WRITE) === 0n) return ENOTCAPABLE;
          fsBytes -= node.data.length;
          node.data = new Uint8Array(0);
          node.size = 0;
          node.mtime = currentRealtime();
        }
      } else {
        if (oflags & O_DIRECTORY || !(oflags & O_CREAT) || !parent)
          return ENOENT;
        if (mustBeDir) return EISDIR;
        const now = currentRealtime();
        node = file(new Uint8Array(0), now);
        parent.entries.set(name, node);
        parent.mtime = now;
      }
      if (node.type === REGULAR_FILE) node.refs++;
      const newFd = allocFd({
        node,
        pos: 0,
        append: Boolean(fdflags & FD_APPEND),
        rights: rightsBase,
        rightsInheriting,
      });
      view().setUint32(fdPtr, newFd, true);
      return OK;
    },
    path_filestat_get: (fd, _flags, pathPtr, pathLen, ptr) => {
      const [err, , , node] = resolve(
        fd,
        text(pathPtr, pathLen),
        RIGHT_PATH_FILESTAT_GET,
      );
      if (err) return err;
      if (!node) return ENOENT;
      putFilestat(ptr, node);
      return OK;
    },
    path_create_directory: (fd, pathPtr, pathLen) => {
      const [err, parent, name, existing] = resolve(
        fd,
        text(pathPtr, pathLen),
        RIGHT_PATH_CREATE_DIRECTORY,
      );
      if (err) return err;
      if (existing || !parent) return EEXIST;
      const now = currentRealtime();
      parent.entries.set(name, dir(now, parent));
      parent.mtime = now;
      return OK;
    },
    path_unlink_file: (fd, pathPtr, pathLen) => {
      const [err, parent, name, node, mustBeDir] = resolve(
        fd,
        text(pathPtr, pathLen),
        RIGHT_PATH_UNLINK_FILE,
      );
      if (err) return err;
      if (!node) return ENOENT;
      if (node.type === DIRECTORY) return EISDIR;
      if (mustBeDir || !parent) return ENOTDIR;
      parent.entries.delete(name);
      releaseNode(node);
      parent.mtime = currentRealtime();
      return OK;
    },
    path_rename: (fd, oldPtr, oldLen, newFd, newPtr, newLen) => {
      const [errA, fromParent, fromName, node] = resolve(
        fd,
        text(oldPtr, oldLen),
        RIGHT_PATH_RENAME_SOURCE,
      );
      if (errA) return errA;
      if (!node) return ENOENT;
      if (!fromParent) return EINVAL;
      const [errB, toParent, toName, target, toMustBeDir] = resolve(
        newFd,
        text(newPtr, newLen),
        RIGHT_PATH_RENAME_TARGET,
      );
      if (errB) return errB;
      if (!toParent) return EINVAL;
      if (toMustBeDir && node.type !== DIRECTORY) return ENOTDIR;
      if (node === target) return OK;
      if (node.type === DIRECTORY) {
        for (let cur = toParent; cur; cur = cur.parent) {
          if (cur === node) return EINVAL;
        }
      }
      if (target) {
        if (node.type === DIRECTORY && target.type !== DIRECTORY)
          return ENOTDIR;
        if (node.type !== DIRECTORY && target.type === DIRECTORY) return EISDIR;
        if (
          node.type === DIRECTORY &&
          target.type === DIRECTORY &&
          target.entries.size
        ) {
          return ENOTEMPTY;
        }
        releaseNode(target);
      }
      const now = currentRealtime();
      fromParent.entries.delete(fromName);
      toParent.entries.set(toName, node);
      if (node.type === DIRECTORY) node.parent = toParent;
      fromParent.mtime = now;
      toParent.mtime = now;
      return OK;
    },

    poll_oneoff: (inPtr, outPtr, count, eventsPtr) => {
      if (count === 0) return EINVAL;
      const d = view();
      const subs = [];
      for (let i = 0; i < count; i++) {
        const sub = inPtr + i * 48;
        const userdata = d.getBigUint64(sub, true);
        const type = d.getUint8(sub + 8);
        if (type === SUB_CLOCK) {
          const clockId = d.getUint32(sub + 16, true);
          const now = peekClock(clockId);
          if (now === null) return EINVAL;
          const timeout = d.getBigUint64(sub + 24, true);
          const absolute = (d.getUint16(sub + 40, true) & 1) !== 0;
          const at = absolute ? timeout : now + timeout;
          subs.push({
            userdata,
            type,
            clockId,
            at,
            delta: at > now ? at - now : 0n,
          });
        } else if (type === SUB_FD_READ || type === SUB_FD_WRITE) {
          subs.push({ userdata, type, fd: d.getUint32(sub + 16, true) });
        } else {
          return EINVAL;
        }
      }

      const fdState = (s) => {
        const entry = fds[s.fd];
        if (!entry) return { ready: true, err: EBADF, avail: 0n };
        if ((entry.rights & RIGHT_POLL_FD_READWRITE) === 0n) {
          return { ready: true, err: ENOTCAPABLE, avail: 0n };
        }
        if (s.type === SUB_FD_READ) {
          if (entry.stdio === 1 || entry.stdio === 2) {
            return { ready: true, err: EBADF, avail: 0n };
          }
          if ((entry.rights & RIGHT_FD_READ) === 0n) {
            return { ready: true, err: ENOTCAPABLE, avail: 0n };
          }
          const avail =
            entry.stdio === 0
              ? BigInt(stdin.length - stdinPos)
              : entry.node?.type === REGULAR_FILE
                ? BigInt(Math.max(0, entry.node.size - entry.pos))
                : 0n;
          return { ready: true, err: OK, avail };
        }
        if (entry.stdio === 0) return { ready: true, err: EBADF, avail: 0n };
        if ((entry.rights & RIGHT_FD_WRITE) === 0n) {
          return { ready: true, err: ENOTCAPABLE, avail: 0n };
        }
        return { ready: true, err: OK, avail: 0n };
      };

      let anyReady = false;
      let minDelta = null;
      for (const s of subs) {
        if (s.type === SUB_CLOCK) {
          if (s.delta === 0n) anyReady = true;
          else if (minDelta === null || s.delta < minDelta) minDelta = s.delta;
        } else if (fdState(s).ready) {
          anyReady = true;
        }
      }
      if (!anyReady && minDelta !== null) {
        monotonicNs += minDelta;
        if (!live) realtimeNs += minDelta;
      }

      let emitted = 0;
      for (const s of subs) {
        let ready = false;
        let err = OK;
        let avail = 0n;
        if (s.type === SUB_CLOCK) {
          // A virtual wait satisfies the earliest timer even when the
          // live wall clock has barely moved.
          ready =
            (!anyReady && s.delta === minDelta) || peekClock(s.clockId) >= s.at;
        } else {
          ({ ready, err, avail } = fdState(s));
        }
        if (!ready) continue;
        const event = outPtr + emitted * 32;
        d.setBigUint64(event, s.userdata, true);
        d.setUint16(event + 8, err, true);
        d.setUint8(event + 10, s.type);
        d.setBigUint64(event + 16, avail, true);
        d.setUint16(event + 24, 0, true);
        emitted++;
      }
      d.setUint32(eventsPtr, emitted, true);
      return OK;
    },
    sched_yield: () => OK,
    random_get: (ptr, len) => {
      const m = bytes();
      if (ptr < 0 || len < 0 || ptr + len > m.length) return EINVAL;
      if (live) {
        for (let off = 0; off < len; off += CRYPTO_CHUNK) {
          checkDeadline();
          const size = Math.min(CRYPTO_CHUNK, len - off);
          globalThis.crypto.getRandomValues(
            m.subarray(ptr + off, ptr + off + size),
          );
        }
        return OK;
      }
      for (let i = 0; i < len; i++) {
        if ((i & 0xffff) === 0) checkDeadline();
        rng ^= BigInt.asUintN(64, rng << 13n);
        rng ^= rng >> 7n;
        rng ^= BigInt.asUintN(64, rng << 17n);
        m[ptr + i] = Number(rng & 0xffn);
      }
      return OK;
    },
    proc_exit: (code) => {
      throw new Exit(code);
    },
  };

  const wrapped = Object.create(null);
  for (const [name, fn] of Object.entries(imports)) {
    wrapped[name] =
      name === "proc_exit"
        ? fn
        : (...callArgs) => {
            checkDeadline();
            return fn(...callArgs);
          };
  }
  const enosys = () => {
    checkDeadline();
    return ENOSYS;
  };
  for (const name of UNIMPLEMENTED_SYSCALLS) {
    wrapped[name] = enosys;
  }

  return {
    imports: wrapped,
    writeStderr: (message) => emit(stderr, encoder.encode(message)),
    bind(mem) {
      memory = mem;
    },
    replayable: !live,
    files: () => (root ? flatten(root) : null),
  };
}
