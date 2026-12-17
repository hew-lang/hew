// WASI preview1 for one Hew program: in-memory files, a stdin buffer, a
// virtual clock and seeded randomness, so a run depends only on its inputs.

const OK = 0;
const EBADF = 8;
const EEXIST = 20;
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

const ALL_RIGHTS = 0x1fffffffn;
// 2023-11-14T22:13:20Z: a fixed epoch keeps realtime reads reproducible.
const EPOCH_NS = 1_700_000_000_000_000_000n;
// Each clock read moves virtual time on by a microsecond, so a loop that
// polls the clock without sleeping still reaches its deadline.
const READ_TICK_NS = 1_000n;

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

let nextInode = 1n;
const dir = () => ({
  type: DIRECTORY,
  ino: nextInode++,
  entries: new Map(),
  mtime: EPOCH_NS,
});
const file = (data) => ({
  type: REGULAR_FILE,
  ino: nextInode++,
  data,
  size: data.length,
  mtime: EPOCH_NS,
});

/** Build a directory tree from `{ "path/name": bytes-or-string }`. */
function tree(files) {
  const root = dir();
  for (const [path, contents] of Object.entries(files)) {
    const parts = path.split("/").filter((p) => p && p !== ".");
    let node = root;
    for (const part of parts.slice(0, -1)) {
      if (!node.entries.has(part)) node.entries.set(part, dir());
      node = node.entries.get(part);
    }
    node.entries.set(parts.at(-1), file(bytesOf(contents)));
  }
  return root;
}

/** Read a directory tree back as `{ "path/name": Uint8Array }`. */
function flatten(node, prefix = "", out = {}) {
  for (const [name, child] of node.entries) {
    const path = prefix + name;
    if (child.type === DIRECTORY) flatten(child, `${path}/`, out);
    else out[path] = child.data.slice(0, child.size);
  }
  return out;
}

function ensureCapacity(node, size) {
  if (size <= node.data.length) return;
  const grown = new Uint8Array(Math.max(size, node.data.length * 2, 64));
  grown.set(node.data.subarray(0, node.size));
  node.data = grown;
}

/**
 * @param {object} options
 * @param {string[]} [options.args] argv, with the program name first
 * @param {Record<string,string>} [options.env]
 * @param {Uint8Array|string} [options.stdin] everything the program can read; EOF after it
 * @param {Record<string,Uint8Array|string>} [options.files] preopened as "." when given
 * @param {number} [options.seed] seed for random_get
 * @param {(bytes: Uint8Array) => void} [options.stdout]
 * @param {(bytes: Uint8Array) => void} [options.stderr]
 * @param {number} [options.deadline] performance.now() value after which any WASI call stops the run
 * @param {number} [options.maxOutputBytes] stdout plus stderr limit
 */
export function createWasi(options = {}) {
  const {
    args = ["main"],
    env = {},
    seed = 1,
    stdout = () => {},
    stderr = () => {},
    deadline = Infinity,
    maxOutputBytes = Infinity,
  } = options;
  const stdin = bytesOf(options.stdin ?? new Uint8Array(0));
  const root = options.files ? tree(options.files) : null;

  let memory = null;
  const view = () => new DataView(memory.buffer);
  const bytes = () => new Uint8Array(memory.buffer);
  const text = (ptr, len) =>
    new TextDecoder().decode(bytes().subarray(ptr, ptr + len));

  // Time is virtual: a sleep returns at once with the clock moved to its
  // deadline, so timers behave as they would natively, only without waiting.
  let virtualNs = EPOCH_NS;
  const now = () => {
    virtualNs += READ_TICK_NS;
    return virtualNs;
  };

  let rng = BigInt.asUintN(64, BigInt(seed)) || 1n;
  let stdinPos = 0;
  let written = 0;

  const fds = [{ stdio: 0 }, { stdio: 1 }, { stdio: 2 }];
  if (root) fds.push({ node: root, preopen: "." });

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
    for (let i = 0; i < count; i++)
      out.push([
        d.getUint32(ptr + i * 8, true),
        d.getUint32(ptr + i * 8 + 4, true),
      ]);
    return out;
  };

  /** Resolve `path` under directory fd `fd` to [parent, name, node?]. */
  const resolve = (fd, path) => {
    const base = fds[fd];
    if (!base?.node || base.node.type !== DIRECTORY) return [ENOTDIR];
    if (path.startsWith("/")) return [ENOTCAPABLE];
    const stack = [base.node];
    const parts = path.split("/").filter((p) => p && p !== ".");
    for (let i = 0; i < parts.length - 1; i++) {
      const part = parts[i];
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
    let name = parts.at(-1);
    if (name === undefined) return [OK, null, null, stack.at(-1)];
    if (name === "..") {
      if (stack.length === 1) return [ENOTCAPABLE];
      stack.pop();
      return [OK, null, null, stack.at(-1)];
    }
    const parent = stack.at(-1);
    return [OK, parent, name, parent.entries.get(name)];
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

    clock_res_get: (_id, ptr) => {
      view().setBigUint64(ptr, READ_TICK_NS, true);
      return OK;
    },
    clock_time_get: (_id, _precision, ptr) => {
      checkDeadline();
      view().setBigUint64(ptr, now(), true);
      return OK;
    },

    fd_write: (fd, iovs, count, writtenPtr) => {
      checkDeadline();
      const entry = fds[fd];
      if (!entry || entry.stdio === 0) return EBADF;
      let total = 0;
      for (const [ptr, len] of iovecs(iovs, count)) {
        const chunk = bytes().slice(ptr, ptr + len);
        total += len;
        if (entry.stdio === 1) emit(stdout, chunk);
        else if (entry.stdio === 2) emit(stderr, chunk);
        else {
          const node = entry.node;
          if (node.type !== REGULAR_FILE) return EISDIR;
          if (entry.append) entry.pos = node.size;
          ensureCapacity(node, entry.pos + len);
          node.data.set(chunk, entry.pos);
          entry.pos += len;
          node.size = Math.max(node.size, entry.pos);
          node.mtime = virtualNs;
        }
      }
      view().setUint32(writtenPtr, total, true);
      return OK;
    },
    fd_read: (fd, iovs, count, readPtr) => {
      checkDeadline();
      const entry = fds[fd];
      if (!entry || entry.stdio === 1 || entry.stdio === 2) return EBADF;
      let total = 0;
      for (const [ptr, len] of iovecs(iovs, count)) {
        let chunk;
        if (entry.stdio === 0) {
          chunk = stdin.subarray(stdinPos, stdinPos + len);
          stdinPos += chunk.length;
        } else {
          const node = entry.node;
          if (node.type !== REGULAR_FILE) return EISDIR;
          chunk = node.data.subarray(
            entry.pos,
            Math.min(node.size, entry.pos + len),
          );
          entry.pos += chunk.length;
        }
        bytes().set(chunk, ptr);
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
      const base = [0, entry.pos, entry.node.size][whence];
      if (base === undefined) return EINVAL;
      const pos = BigInt(base) + offset;
      if (pos < 0n) return EINVAL;
      entry.pos = Number(pos);
      view().setBigUint64(resultPtr, pos, true);
      return OK;
    },
    fd_close: (fd) => {
      if (!fds[fd] || fd < 3) return EBADF;
      fds[fd] = undefined;
      return OK;
    },
    fd_sync: (fd) => (fds[fd] ? OK : EBADF),
    fd_fdstat_get: (fd, ptr) => {
      const entry = fds[fd];
      if (!entry) return EBADF;
      const d = view();
      d.setUint8(ptr, entry.node ? entry.node.type : CHARACTER_DEVICE);
      d.setUint16(ptr + 2, entry.append ? FD_APPEND : 0, true);
      d.setBigUint64(ptr + 8, ALL_RIGHTS, true);
      d.setBigUint64(ptr + 16, ALL_RIGHTS, true);
      return OK;
    },
    fd_fdstat_set_flags: (fd, flags) => {
      if (!fds[fd]) return EBADF;
      fds[fd].append = Boolean(flags & FD_APPEND);
      return OK;
    },
    fd_filestat_get: (fd, ptr) => {
      const entry = fds[fd];
      if (!entry) return EBADF;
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
      _rightsBase,
      _rightsInheriting,
      fdflags,
      fdPtr,
    ) => {
      checkDeadline();
      const [err, parent, name, existing] = resolve(fd, text(pathPtr, pathLen));
      if (err) return err;
      let node = existing;
      if (node) {
        if (oflags & O_CREAT && oflags & O_EXCL) return EEXIST;
        if (oflags & O_DIRECTORY && node.type !== DIRECTORY) return ENOTDIR;
        if (oflags & O_TRUNC) {
          if (node.type === DIRECTORY) return EISDIR;
          node.size = 0;
          node.mtime = virtualNs;
        }
      } else {
        if (!(oflags & O_CREAT) || !parent) return ENOENT;
        node = file(new Uint8Array(0));
        node.mtime = virtualNs;
        parent.entries.set(name, node);
      }
      fds.push({ node, pos: 0, append: Boolean(fdflags & FD_APPEND) });
      view().setUint32(fdPtr, fds.length - 1, true);
      return OK;
    },
    path_filestat_get: (fd, _flags, pathPtr, pathLen, ptr) => {
      const [err, , , node] = resolve(fd, text(pathPtr, pathLen));
      if (err) return err;
      if (!node) return ENOENT;
      putFilestat(ptr, node);
      return OK;
    },
    path_create_directory: (fd, pathPtr, pathLen) => {
      const [err, parent, name, existing] = resolve(fd, text(pathPtr, pathLen));
      if (err) return err;
      if (existing || !parent) return EEXIST;
      parent.entries.set(name, dir());
      return OK;
    },
    path_unlink_file: (fd, pathPtr, pathLen) => {
      const [err, parent, name, node] = resolve(fd, text(pathPtr, pathLen));
      if (err) return err;
      if (!node) return ENOENT;
      if (node.type === DIRECTORY) return EISDIR;
      parent.entries.delete(name);
      return OK;
    },
    path_rename: (fd, oldPtr, oldLen, newFd, newPtr, newLen) => {
      const [errA, fromParent, fromName, node] = resolve(
        fd,
        text(oldPtr, oldLen),
      );
      if (errA) return errA;
      if (!node || !fromParent) return ENOENT;
      const [errB, toParent, toName, target] = resolve(
        newFd,
        text(newPtr, newLen),
      );
      if (errB) return errB;
      if (!toParent) return EINVAL;
      if (
        target?.type === DIRECTORY &&
        (node.type !== DIRECTORY || target.entries.size)
      ) {
        return node.type === DIRECTORY ? ENOTEMPTY : EISDIR;
      }
      fromParent.entries.delete(fromName);
      toParent.entries.set(toName, node);
      return OK;
    },

    poll_oneoff: (inPtr, outPtr, count, eventsPtr) => {
      checkDeadline();
      const d = view();
      let wake = null;
      for (let i = 0; i < count; i++) {
        const sub = inPtr + i * 48;
        if (d.getUint8(sub + 8) !== 0) continue;
        const timeout = d.getBigUint64(sub + 24, true);
        const absolute = d.getUint16(sub + 40, true) & 1;
        const at = absolute ? timeout : virtualNs + timeout;
        if (wake === null || at < wake) wake = at;
      }
      if (wake !== null && wake > virtualNs) virtualNs = wake;
      for (let i = 0; i < count; i++) {
        const sub = inPtr + i * 48;
        const event = outPtr + i * 32;
        d.setBigUint64(event, d.getBigUint64(sub, true), true);
        d.setUint16(event + 8, OK, true);
        d.setUint8(event + 10, d.getUint8(sub + 8));
        d.setBigUint64(event + 16, 0n, true);
        d.setUint16(event + 24, 0, true);
      }
      d.setUint32(eventsPtr, count, true);
      return OK;
    },
    sched_yield: () => {
      checkDeadline();
      return OK;
    },
    random_get: (ptr, len) => {
      const m = bytes();
      for (let i = 0; i < len; i++) {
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

  return {
    imports: new Proxy(imports, {
      get: (target, name) => target[name] ?? (() => ENOSYS),
    }),
    bind(mem) {
      memory = mem;
    },
    /** The program's files after the run, when it was given any. */
    files: () => (root ? flatten(root) : null),
  };
}
