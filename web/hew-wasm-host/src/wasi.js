// In-memory WASI preview1 host (seeded deterministic or `live: true`).

const OK = 0,
  EBADF = 8,
  EEXIST = 20,
  EFAULT = 21,
  EFBIG = 22,
  EINVAL = 28,
  EISDIR = 31,
  ENOENT = 44,
  ENOSYS = 52,
  ENOTDIR = 54,
  ENOTEMPTY = 55,
  ESPIPE = 70,
  ENOTCAPABLE = 76;

const CHARACTER_DEVICE = 2,
  DIRECTORY = 3,
  REGULAR_FILE = 4;

const O_CREAT = 1,
  O_DIRECTORY = 2,
  O_EXCL = 4,
  O_TRUNC = 8,
  FD_APPEND = 1;

const CLOCK_REALTIME = 0,
  CLOCK_MONOTONIC = 1;

const SUB_CLOCK = 0,
  SUB_FD_READ = 1,
  SUB_FD_WRITE = 2;

const R_READ = 1n << 1n,
  R_SEEK = 1n << 2n,
  R_SET_FLAGS = 1n << 3n,
  R_SYNC = 1n << 4n,
  R_TELL = 1n << 5n,
  R_WRITE = 1n << 6n,
  R_MKDIR = 1n << 9n,
  R_CREATE = 1n << 10n,
  R_OPEN = 1n << 13n,
  R_READDIR = 1n << 14n,
  R_RENAME_SRC = 1n << 16n,
  R_RENAME_DST = 1n << 17n,
  R_PATH_STAT = 1n << 18n,
  R_SET_SIZE = 1n << 19n,
  R_FD_STAT = 1n << 21n,
  R_UNLINK = 1n << 26n,
  R_POLL = 1n << 27n,
  ALL_RIGHTS = 0x1fffffffn;
// Retain SEEK/TELL on stdio so wasi-libc `isatty()` stays false (non-TTY buffer).
const STDIO_BASE = R_SEEK | R_TELL | R_FD_STAT | R_POLL;
const STDIO_IN_RIGHTS = STDIO_BASE | R_READ;
const STDIO_OUT_RIGHTS = STDIO_BASE | R_WRITE;

const MAX_FILE_BYTES = 256 * 1024 * 1024,
  CRYPTO_CHUNK = 65536,
  EPOCH_NS = 1_700_000_000_000_000_000n,
  READ_TICK_NS = 1_000n,
  EMPTY = new Uint8Array(0),
  UNIMPLEMENTED_SYSCALLS =
    "fd_advise fd_allocate fd_datasync fd_fdstat_set_rights fd_filestat_set_size fd_filestat_set_times fd_pread fd_pwrite fd_renumber fd_tell path_filestat_set_times path_link path_readlink path_remove_directory path_symlink proc_raise sock_accept sock_recv sock_send sock_shutdown".split(
      " ",
    );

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
    maxOutputBytes = Infinity,
    maxFsBytes = MAX_FILE_BYTES,
  } = options;
  let { deadline = Infinity } = options;
  for (const [name, val] of [
    ["deadline", deadline],
    ["maxOutputBytes", maxOutputBytes],
    ["maxFsBytes", maxFsBytes],
  ]) {
    if (typeof val !== "number" || Number.isNaN(val) || val < 0) {
      throw new RangeError(`${name} must be a non-negative number`);
    }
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
      node.data = EMPTY;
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

  const stdin = bytesOf(options.stdin ?? EMPTY);
  const root = options.files ? tree(options.files) : null;

  let memory = null;
  const view = () => new DataView(memory.buffer);
  const bytes = () => new Uint8Array(memory.buffer);
  const u32 = (p, v) => view().setUint32(p, v, true);
  const u64 = (p, v) => view().setBigUint64(p, v, true);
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
    { stdio: 0, rights: STDIO_IN_RIGHTS, inh: 0n },
    { stdio: 1, rights: STDIO_OUT_RIGHTS, inh: 0n },
    { stdio: 2, rights: STDIO_OUT_RIGHTS, inh: 0n },
  ];
  const freeFds = [];
  if (root) {
    fds.push({ node: root, preopen: ".", rights: ALL_RIGHTS, inh: ALL_RIGHTS });
  }
  const allocFd = (e) => {
    const fd = freeFds.length ? freeFds.pop() : fds.length;
    fds[fd] = e;
    return fd;
  };

  const checkDeadline = () => {
    if (performance.now() > deadline) throw new BudgetExceeded("time");
  };

  const envList = Object.entries(env).map(([k, v]) => `${k}=${v}`);
  const putStrings = (list, ptrs, buf) => {
    for (const s of list) {
      u32(ptrs, buf);
      ptrs += 4;
      const b = encoder.encode(`${s}\0`);
      bytes().set(b, buf);
      buf += b.length;
    }
    return OK;
  };
  const putSizes = (list, countPtr, sizePtr) => {
    u32(countPtr, list.length);
    u32(
      sizePtr,
      list.reduce((n, s) => n + encoder.encode(s).length + 1, 0),
    );
    return OK;
  };

  const iovecs = (ptr, count, outPtr, mem) => {
    if (
      ptr < 0 ||
      count < 0 ||
      ptr + count * 8 > mem.length ||
      outPtr < 0 ||
      outPtr + 4 > mem.length
    ) {
      return null;
    }
    const d = view();
    const out = [];
    for (let i = 0; i < count; i++) {
      checkDeadline();
      const base = d.getUint32(ptr + i * 8, true);
      const len = d.getUint32(ptr + i * 8 + 4, true);
      if (base + len > mem.length) return null;
      out.push([base, len]);
    }
    return out;
  };

  const lack = (rights, need) => (rights & need) === 0n;
  const resolve = (fd, p, l, right = 0n) => {
    const base = fds[fd];
    if (!base) return [EBADF];
    if (base.node?.type !== DIRECTORY) return [ENOTDIR];
    if (right && lack(base.rights, right)) return [ENOTCAPABLE];
    const path = text(p, l);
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
    u64(ptr, 0n);
    u64(ptr + 8, node ? node.ino : 0n);
    view().setUint8(ptr + 16, node ? node.type : CHARACTER_DEVICE);
    u64(ptr + 24, 1n);
    u64(ptr + 32, BigInt(node?.type === REGULAR_FILE ? node.size : 0));
    const t = node ? node.mtime : 0n;
    for (const off of [40, 48, 56]) u64(ptr + off, t);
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
      u64(ptr, id === CLOCK_REALTIME && live ? 1_000_000n : READ_TICK_NS);
      return OK;
    },
    clock_time_get: (id, _precision, ptr) => {
      const t = readClock(id);
      if (t === null) return EINVAL;
      u64(ptr, t);
      return OK;
    },

    fd_write: (fd, iovs, count, writtenPtr) => {
      const entry = fds[fd];
      if (!entry || entry.stdio === 0) return EBADF;
      if (lack(entry.rights, R_WRITE)) return ENOTCAPABLE;
      const mem = bytes();
      const vecs = iovecs(iovs, count, writtenPtr, mem);
      if (!vecs) return EFAULT;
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
      u32(writtenPtr, total);
      return OK;
    },
    fd_read: (fd, iovs, count, readPtr) => {
      const entry = fds[fd];
      if (!entry || entry.stdio === 1 || entry.stdio === 2) return EBADF;
      if (lack(entry.rights, R_READ)) return ENOTCAPABLE;
      const mem = bytes();
      const vecs = iovecs(iovs, count, readPtr, mem);
      if (!vecs) return EFAULT;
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
              ? EMPTY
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
      u32(readPtr, total);
      return OK;
    },
    fd_seek: (fd, offset, whence, resultPtr) => {
      const entry = fds[fd];
      if (!entry) return EBADF;
      if (!entry.node || entry.node.type !== REGULAR_FILE) return ESPIPE;
      const need = whence === 1 && offset === 0n ? R_TELL : R_SEEK;
      if (lack(entry.rights, need)) return ENOTCAPABLE;
      const base = [0, entry.pos, entry.node.size][whence];
      if (base === undefined) return EINVAL;
      const pos = BigInt(base) + offset;
      if (pos < 0n) return EINVAL;
      if (pos > BigInt(Number.MAX_SAFE_INTEGER)) return EFBIG;
      entry.pos = Number(pos);
      u64(resultPtr, pos);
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
      const e = fds[fd];
      return !e ? EBADF : lack(e.rights, R_SYNC) ? ENOTCAPABLE : OK;
    },
    fd_fdstat_get: (fd, ptr) => {
      const e = fds[fd];
      if (!e) return EBADF;
      const d = view();
      d.setUint8(ptr, e.node ? e.node.type : CHARACTER_DEVICE);
      d.setUint16(ptr + 2, e.append ? FD_APPEND : 0, true);
      u64(ptr + 8, e.rights);
      u64(ptr + 16, e.inh);
      return OK;
    },
    fd_fdstat_set_flags: (fd, flags) => {
      const e = fds[fd];
      if (!e) return EBADF;
      if (lack(e.rights, R_SET_FLAGS)) return ENOTCAPABLE;
      e.append = Boolean(flags & FD_APPEND);
      return OK;
    },
    fd_filestat_get: (fd, ptr) => {
      const e = fds[fd];
      if (!e) return EBADF;
      if (lack(e.rights, R_FD_STAT)) return ENOTCAPABLE;
      putFilestat(ptr, e.node);
      return OK;
    },
    fd_prestat_get: (fd, ptr) => {
      const e = fds[fd];
      if (!e?.preopen) return EBADF;
      view().setUint8(ptr, 0);
      u32(ptr + 4, encoder.encode(e.preopen).length);
      return OK;
    },
    fd_prestat_dir_name: (fd, ptr, len) => {
      const e = fds[fd];
      if (!e?.preopen) return EBADF;
      bytes().set(encoder.encode(e.preopen).subarray(0, len), ptr);
      return OK;
    },
    fd_readdir: (fd, buf, len, cookie, usedPtr) => {
      const e = fds[fd];
      if (!e) return EBADF;
      if (e.node?.type !== DIRECTORY) return ENOTDIR;
      if (lack(e.rights, R_READDIR)) return ENOTCAPABLE;
      const listing = [
        [".", e.node],
        ["..", e.node],
        ...[...e.node.entries].sort(([a], [b]) => (a < b ? -1 : a > b ? 1 : 0)),
      ];
      let used = 0;
      for (let i = Number(cookie); i < listing.length && used < len; i++) {
        checkDeadline();
        const [name, node] = listing[i];
        const nb = encoder.encode(name);
        const rec = new Uint8Array(24 + nb.length);
        const rv = new DataView(rec.buffer);
        rv.setBigUint64(0, BigInt(i + 1), true);
        rv.setBigUint64(8, node.ino, true);
        rv.setUint32(16, nb.length, true);
        rv.setUint8(20, node.type);
        rec.set(nb, 24);
        const take = Math.min(rec.length, len - used);
        bytes().set(rec.subarray(0, take), buf + used);
        used += take;
      }
      u32(usedPtr, used);
      return OK;
    },

    path_open: (
      fd,
      _lookup,
      pathPtr,
      pathLen,
      oflags,
      rightsBase,
      inh,
      fdflags,
      fdPtr,
    ) => {
      const [err, parent, name, existing, mustBeDir] = resolve(
        fd,
        pathPtr,
        pathLen,
        R_OPEN,
      );
      if (err) return err;
      const base = fds[fd];
      if ((rightsBase & ~base.inh) !== 0n || (inh & ~base.inh) !== 0n) {
        return ENOTCAPABLE;
      }
      if (oflags & O_CREAT && lack(base.rights, R_CREATE)) return ENOTCAPABLE;
      if (oflags & O_TRUNC && lack(base.rights, R_SET_SIZE)) return ENOTCAPABLE;
      let node = existing;
      if (node) {
        if (oflags & O_CREAT && oflags & O_EXCL) return EEXIST;
        if (oflags & O_DIRECTORY && node.type !== DIRECTORY) return ENOTDIR;
        if (oflags & O_TRUNC) {
          if (node.type === DIRECTORY) return EISDIR;
          if (lack(rightsBase, R_WRITE)) return ENOTCAPABLE;
          fsBytes -= node.data.length;
          node.data = EMPTY;
          node.size = 0;
          node.mtime = currentRealtime();
        }
      } else {
        if (oflags & O_DIRECTORY || !(oflags & O_CREAT) || !parent)
          return ENOENT;
        if (mustBeDir) return EISDIR;
        const now = currentRealtime();
        node = file(EMPTY, now);
        parent.entries.set(name, node);
        parent.mtime = now;
      }
      if (node.type === REGULAR_FILE) node.refs++;
      u32(
        fdPtr,
        allocFd({
          node,
          pos: 0,
          append: Boolean(fdflags & FD_APPEND),
          rights: rightsBase,
          inh,
        }),
      );
      return OK;
    },
    path_filestat_get: (fd, _flags, pathPtr, pathLen, ptr) => {
      const [err, , , node] = resolve(fd, pathPtr, pathLen, R_PATH_STAT);
      if (err) return err;
      if (!node) return ENOENT;
      putFilestat(ptr, node);
      return OK;
    },
    path_create_directory: (fd, pathPtr, pathLen) => {
      const [err, parent, name, existing] = resolve(
        fd,
        pathPtr,
        pathLen,
        R_MKDIR,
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
        pathPtr,
        pathLen,
        R_UNLINK,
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
    path_rename: (fd, op, ol, newFd, np, nl) => {
      const [eA, fp, fn, node] = resolve(fd, op, ol, R_RENAME_SRC);
      if (eA) return eA;
      if (!node) return ENOENT;
      if (!fp) return EINVAL;
      const [eB, tp, tn, target, toDir] = resolve(newFd, np, nl, R_RENAME_DST);
      if (eB) return eB;
      if (!tp) return EINVAL;
      if (toDir && node.type !== DIRECTORY) return ENOTDIR;
      if (node === target) return OK;
      if (node.type === DIRECTORY) {
        for (let c = tp; c; c = c.parent) if (c === node) return EINVAL;
      }
      if (target) {
        const nd = node.type === DIRECTORY,
          td = target.type === DIRECTORY;
        if (nd && !td) return ENOTDIR;
        if (!nd && td) return EISDIR;
        if (nd && td && target.entries.size) return ENOTEMPTY;
        releaseNode(target);
      }
      const now = currentRealtime();
      fp.entries.delete(fn);
      tp.entries.set(tn, node);
      if (node.type === DIRECTORY) node.parent = tp;
      fp.mtime = tp.mtime = now;
      return OK;
    },

    poll_oneoff: (inPtr, outPtr, count, eventsPtr) => {
      if (count === 0) return EINVAL;
      const d = view(),
        subs = [];
      for (let i = 0; i < count; i++) {
        const sub = inPtr + i * 48,
          userdata = d.getBigUint64(sub, true),
          type = d.getUint8(sub + 8);
        if (type === SUB_CLOCK) {
          const clockId = d.getUint32(sub + 16, true),
            now = peekClock(clockId);
          if (now === null) return EINVAL;
          const t = d.getBigUint64(sub + 24, true),
            at = d.getUint16(sub + 40, true) & 1 ? t : now + t;
          subs.push({
            userdata,
            type,
            clockId,
            at,
            delta: at > now ? at - now : 0n,
          });
        } else if (type === SUB_FD_READ || type === SUB_FD_WRITE) {
          subs.push({ userdata, type, fd: d.getUint32(sub + 16, true) });
        } else return EINVAL;
      }

      const fdState = (s) => {
        const e = fds[s.fd];
        if (!e) return [EBADF, 0n];
        if (lack(e.rights, R_POLL)) return [ENOTCAPABLE, 0n];
        if (s.type === SUB_FD_READ) {
          if (e.stdio === 1 || e.stdio === 2) return [EBADF, 0n];
          if (lack(e.rights, R_READ)) return [ENOTCAPABLE, 0n];
          return [
            OK,
            e.stdio === 0
              ? BigInt(stdin.length - stdinPos)
              : e.node?.type === REGULAR_FILE
                ? BigInt(Math.max(0, e.node.size - e.pos))
                : 0n,
          ];
        }
        return e.stdio === 0
          ? [EBADF, 0n]
          : [lack(e.rights, R_WRITE) ? ENOTCAPABLE : OK, 0n];
      };

      let anyReady = false,
        minDelta = null;
      for (const s of subs) {
        if (s.type === SUB_CLOCK) {
          if (s.delta === 0n) anyReady = true;
          else if (minDelta === null || s.delta < minDelta) minDelta = s.delta;
        } else anyReady = true;
      }
      if (!anyReady && minDelta !== null) {
        monotonicNs += minDelta;
        if (!live) realtimeNs += minDelta;
      }

      let emitted = 0;
      for (const s of subs) {
        let err = OK,
          avail = 0n;
        if (s.type === SUB_CLOCK) {
          if (
            !(
              (!anyReady && s.delta === minDelta) ||
              peekClock(s.clockId) >= s.at
            )
          )
            continue;
        } else [err, avail] = fdState(s);
        const ev = outPtr + emitted++ * 32;
        u64(ev, s.userdata);
        d.setUint16(ev + 8, err, true);
        d.setUint8(ev + 10, s.type);
        u64(ev + 16, avail);
        d.setUint16(ev + 24, 0, true);
      }
      u32(eventsPtr, emitted);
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
    /** Move the guest's clock and deadline past a wait for its host. */
    elapse: (ms) => {
      deadline += ms;
      const ns = BigInt(Math.ceil(ms * 1e6));
      monotonicNs += ns;
      if (!live) realtimeNs += ns;
    },
    files: () => (root ? flatten(root) : null),
  };
}
