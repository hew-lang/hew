import { chargeAllocation, STRING_BYTES } from "./allocation.js";

/** The VM's owned UTF-8 string storage. Scalar positions use the same
 * bounded-stride index as native strings; no prefix is rescanned on access. */
const INDEX_STRIDE = 32;
const ENCODER = new TextEncoder();
const DECODER = new TextDecoder("utf-8", { fatal: true, ignoreBOM: true });

interface StringStorage {
  bytes: Uint8Array;
  byteLength: number;
  scalarLength: number;
  offsets: number[] | null;
  owners: number;
  /** A compiler literal: never counted, charged or written, like the
   * native image constant whose owner count is immortal. */
  immortal: boolean;
}

function scalarWidth(first: number): number {
  return first < 0x80 ? 1 : first < 0xe0 ? 2 : first < 0xf0 ? 3 : 4;
}

function indexStorage(
  storage: StringStorage,
  byte: number,
  scalar: number,
): void {
  const offsets = storage.offsets!;
  while (byte < storage.byteLength) {
    if (scalar % INDEX_STRIDE === 0) offsets[scalar / INDEX_STRIDE] = byte;
    byte += scalarWidth(storage.bytes[byte]!);
    scalar++;
  }
}

function newStorage(bytes: Uint8Array, capacity = bytes.length): StringStorage {
  chargeAllocation(STRING_BYTES + capacity);
  const buffer = new Uint8Array(capacity);
  buffer.set(bytes);
  let scalars = 0;
  for (let at = 0; at < bytes.length; at += scalarWidth(bytes[at]!)) scalars++;
  const storage: StringStorage = {
    bytes: buffer,
    byteLength: bytes.length,
    scalarLength: scalars,
    offsets: scalars === bytes.length ? null : [],
    owners: 1,
    immortal: false,
  };
  if (storage.offsets) indexStorage(storage, 0, 0);
  return storage;
}

function immutableStorage(bytes: Uint8Array): StringStorage {
  if (bytes.length === 1 && bytes[0]! < 0x80) {
    return IMMORTAL_ASCII[bytes[0]!]!;
  }
  return newStorage(bytes);
}

export class IndexedString {
  readonly kind = "string";
  storageChanged?: () => void;
  prepareGrowth?: (capacity: number, detached: boolean) => void;
  private storage: StringStorage | null;

  private constructor(
    storage: StringStorage,
    private readonly plain = false,
  ) {
    this.storage = storage;
  }

  /** A `char` is a plain value: its copies are this one, and none of them
   * releases it. */
  static fromChar(text: string): IndexedString {
    const code = text.charCodeAt(0);
    return new IndexedString(
      code < 0x80 ? IMMORTAL_ASCII[code]! : IndexedString.literal(text).live(),
      true,
    );
  }

  static fromText(text: string): IndexedString {
    if (text.length === 1) {
      const code = text.charCodeAt(0);
      if (code < 0x80) return new IndexedString(IMMORTAL_ASCII[code]!);
    }
    return new IndexedString(newStorage(ENCODER.encode(text)));
  }

  /** A literal shares its storage with every evaluation; growth copies it. */
  static literal(text: string): IndexedString {
    const storage = newStorage(ENCODER.encode(text));
    storage.immortal = true;
    storage.owners = 2;
    return new IndexedString(storage);
  }

  /** Return an immortal managed string for `"true"` or `"false"`, matching native. */
  static fromBool(value: boolean): IndexedString {
    return new IndexedString(value ? IMMORTAL_TRUE : IMMORTAL_FALSE);
  }

  private live(): StringStorage {
    if (!this.storage) throw new Error("cannot read a released string");
    return this.storage;
  }

  get value(): string {
    return DECODER.decode(this.encoded());
  }

  get scalarLength(): number {
    return this.live().scalarLength;
  }

  get byteLength(): number {
    return this.live().byteLength;
  }

  /** The same UTF-8 backing retained by clones; indexing metadata is excluded. */
  managedStorage(): { identity: object; capacity: number } {
    const storage = this.live();
    return {
      identity: storage,
      capacity: storage.immortal ? 0 : storage.bytes.length,
    };
  }

  encoded(): Uint8Array {
    const storage = this.live();
    return storage.bytes.subarray(0, storage.byteLength);
  }

  clone(): IndexedString {
    if (this.plain) return this;
    const storage = this.live();
    if (!storage.immortal) storage.owners++;
    return new IndexedString(storage);
  }

  /** Retain immortal or exact-capacity storage in O(1), or compact excess
   * append slack into a fresh exact-capacity copy so tight-budget recipients
   * are never charged spare growth capacity. Empty returns a zero-byte empty. */
  retainOrCompact(): IndexedString {
    const storage = this.live();
    if (storage.byteLength === 0) return IndexedString.fromText("");
    if (storage.immortal || storage.bytes.length === storage.byteLength) {
      return this.clone();
    }
    return new IndexedString(newStorage(this.encoded()));
  }

  release(): void {
    if (this.storage && !this.plain) {
      if (!this.storage.immortal) this.storage.owners--;
      this.storage = null;
    }
  }

  scalarOffset(index: number): number | undefined {
    const storage = this.live();
    if (
      !Number.isSafeInteger(index) ||
      index < 0 ||
      index > storage.scalarLength
    )
      return undefined;
    if (index === storage.scalarLength) return storage.byteLength;
    if (!storage.offsets) return index;
    let byte = storage.offsets[Math.floor(index / INDEX_STRIDE)]!;
    for (let tail = index % INDEX_STRIDE; tail > 0; tail--)
      byte += scalarWidth(storage.bytes[byte]!);
    return byte;
  }

  cursorStep(byte: number): [string, number] {
    const storage = this.live();
    const first = storage.bytes[byte];
    if (
      !Number.isSafeInteger(byte) ||
      byte < 0 ||
      byte >= storage.byteLength ||
      first === undefined ||
      (first & 0xc0) === 0x80
    )
      return ["\0", -1];
    const next = byte + scalarWidth(first);
    return [DECODER.decode(storage.bytes.subarray(byte, next)), next];
  }

  cursorStepBack(end: number): [string, number] {
    const storage = this.live();
    if (
      !Number.isSafeInteger(end) ||
      end <= 0 ||
      end > storage.byteLength ||
      (end < storage.byteLength && (storage.bytes[end]! & 0xc0) === 0x80)
    )
      return ["\0", -1];
    let start = end - 1;
    while (start > 0 && (storage.bytes[start]! & 0xc0) === 0x80) start--;
    return [DECODER.decode(storage.bytes.subarray(start, end)), start];
  }

  at(index: number): string | undefined {
    if (index === this.scalarLength) return undefined;
    const byte = this.scalarOffset(index);
    if (byte === undefined) return undefined;
    const storage = this.live();
    return DECODER.decode(
      storage.bytes.subarray(byte, byte + scalarWidth(storage.bytes[byte]!)),
    );
  }

  slice(start: number, end: number): IndexedString | undefined {
    const from = this.scalarOffset(start);
    const to = this.scalarOffset(end);
    if (from === undefined || to === undefined || from > to) return undefined;
    return new IndexedString(
      immutableStorage(this.live().bytes.subarray(from, to)),
    );
  }

  /** Whether the text from `start` to `end` starts with `other`, or equals it
   * when `whole`, without copying. Undefined for a range outside the text. */
  sliceMatches(
    start: number,
    end: number,
    other: IndexedString,
    whole: boolean,
  ): boolean | undefined {
    const from = this.scalarOffset(start);
    const to = this.scalarOffset(end);
    if (from === undefined || to === undefined || from > to) return undefined;
    const target = other.encoded();
    const length = to - from;
    if (whole ? target.length !== length : target.length > length) return false;
    const bytes = this.live().bytes;
    return target.every((byte, at) => bytes[from + at] === byte);
  }

  private scalarIndex(byte: number): number {
    const storage = this.live();
    if (!storage.offsets) return byte;
    if (byte === storage.byteLength) return storage.scalarLength;
    let low = 0;
    let high = storage.offsets.length;
    while (low + 1 < high) {
      const mid = Math.floor((low + high) / 2);
      if (storage.offsets[mid]! <= byte) low = mid;
      else high = mid;
    }
    let scalar = low * INDEX_STRIDE;
    for (
      let at = storage.offsets[low]!;
      at < byte;
      at += scalarWidth(storage.bytes[at]!)
    )
      scalar++;
    return scalar;
  }

  find(needle: IndexedString, start = 0): number | undefined {
    const from = this.scalarOffset(start);
    if (from === undefined) return undefined;
    const bytes = this.encoded();
    const pattern = needle.encoded();
    if (pattern.length === 0) return start;
    // KMP searches only the suffix requested by the caller. Decoding the
    // complete value for String.indexOf would rescan its prefix on every call.
    const prefixes = new Array<number>(pattern.length).fill(0);
    for (let i = 1, matched = 0; i < pattern.length; i++) {
      while (matched && pattern[i] !== pattern[matched])
        matched = prefixes[matched - 1]!;
      if (pattern[i] === pattern[matched]) matched++;
      prefixes[i] = matched;
    }
    for (let i = from, matched = 0; i < bytes.length; i++) {
      while (matched && bytes[i] !== pattern[matched])
        matched = prefixes[matched - 1]!;
      if (bytes[i] === pattern[matched]) matched++;
      if (matched === pattern.length) return this.scalarIndex(i + 1 - matched);
    }
    return undefined;
  }

  /** Concatenation borrows both inputs. Retain an immortal or exact-capacity
   * operand in O(1) when the other is empty; otherwise copy their UTF-8
   * directly into one exact-capacity allocation. */
  concat(suffix: IndexedString): IndexedString {
    const prefix = this.live();
    const tail = suffix.live();
    if (prefix.byteLength === 0) {
      return tail.byteLength === 0
        ? IndexedString.fromText("")
        : suffix.retainOrCompact();
    }
    if (tail.byteLength === 0) {
      return this.retainOrCompact();
    }
    chargeAllocation(prefix.byteLength + tail.byteLength);
    const bytes = new Uint8Array(prefix.byteLength + tail.byteLength);
    bytes.set(this.encoded());
    bytes.set(suffix.encoded(), prefix.byteLength);
    const scalarLength = prefix.scalarLength + tail.scalarLength;
    const storage: StringStorage = {
      bytes,
      byteLength: bytes.length,
      scalarLength,
      offsets:
        scalarLength === bytes.length ? null : (prefix.offsets?.slice() ?? []),
      owners: 1,
      immortal: false,
    };
    if (storage.offsets) {
      if (prefix.offsets)
        indexStorage(storage, prefix.byteLength, prefix.scalarLength);
      else indexStorage(storage, 0, 0);
    }
    return new IndexedString(storage);
  }

  /** Consume this receiver, retaining the suffix's borrowed snapshot. */
  append(
    suffix: IndexedString,
    observe?: { stringCopied(bytes: number): void },
  ): IndexedString {
    const bytes = suffix.encoded();
    const added = suffix.scalarLength;
    if (!bytes.length) return this;
    let storage = this.live();
    const oldLength = storage.byteLength;
    const oldScalars = storage.scalarLength;
    const newLength = oldLength + bytes.length;
    if (oldLength === 0 && bytes.length === 1 && bytes[0]! < 0x80) {
      if (!storage.immortal) storage.owners--;
      this.storage = IMMORTAL_ASCII[bytes[0]!]!;
      return this;
    }
    // An empty receiver has no allocation. Native append starts it at
    // the suffix length and grows geometrically on subsequent appends.
    const capacity =
      storage.bytes.length === 0
        ? newLength
        : newLength > storage.bytes.length
          ? Math.max(newLength, storage.bytes.length * 2, 16)
          : storage.bytes.length;
    const changed = storage.owners !== 1 || capacity !== storage.bytes.length;
    if (changed) this.prepareGrowth?.(capacity, storage.owners !== 1);
    if (storage.owners !== 1) {
      if (!storage.immortal) storage.owners--;
      storage = newStorage(this.encoded(), capacity);
      this.storage = storage;
    } else if (capacity !== storage.bytes.length) {
      chargeAllocation(capacity);
      const buffer = new Uint8Array(capacity);
      buffer.set(storage.bytes.subarray(0, oldLength));
      storage.bytes = buffer;
    }
    observe?.stringCopied(bytes.length + (changed ? oldLength : 0));
    if (changed) this.storageChanged?.();
    storage.bytes.set(bytes, oldLength);
    storage.byteLength = newLength;
    storage.scalarLength += added;
    if (storage.scalarLength !== newLength) {
      if (storage.offsets) indexStorage(storage, oldLength, oldScalars);
      else {
        storage.offsets = [];
        indexStorage(storage, 0, 0);
      }
    }
    return this;
  }
}

const IMMORTAL_TRUE: StringStorage = (() => {
  const storage = newStorage(ENCODER.encode("true"));
  storage.immortal = true;
  storage.owners = 2;
  return storage;
})();

const IMMORTAL_FALSE: StringStorage = (() => {
  const storage = newStorage(ENCODER.encode("false"));
  storage.immortal = true;
  storage.owners = 2;
  return storage;
})();

const IMMORTAL_ASCII: StringStorage[] = Array.from({ length: 128 }, (_, b) => ({
  bytes: Uint8Array.of(b),
  byteLength: 1,
  scalarLength: 1,
  offsets: null,
  owners: 2,
  immortal: true,
}));

export function charValue(value: string): IndexedString {
  return IndexedString.fromChar(value);
}

export function stringValue(value: string): IndexedString {
  return IndexedString.fromText(value);
}

/** An empty literal is an ordinary empty string, as native null is. */
export function literalValue(value: string): IndexedString {
  return value ? IndexedString.literal(value) : IndexedString.fromText(value);
}

/** Return an immortal string handle for `"true"` or `"false"`, matching native. */
export function boolStringValue(value: boolean): IndexedString {
  return IndexedString.fromBool(value);
}
