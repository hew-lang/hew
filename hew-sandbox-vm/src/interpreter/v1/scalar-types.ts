export interface IntegerType {
  readonly bits: bigint;
  readonly signed: boolean;
}

const SIGNED_64 = { bits: 64n, signed: true };
const UNSIGNED_64 = { bits: 64n, signed: false };
const INTEGER_TYPES: ReadonlyMap<string, IntegerType> = new Map([
  ["i8", { bits: 8n, signed: true }],
  ["i16", { bits: 16n, signed: true }],
  ["i32", { bits: 32n, signed: true }],
  ["i64", SIGNED_64],
  ["isize", SIGNED_64],
  ["duration", SIGNED_64],
  ["u8", { bits: 8n, signed: false }],
  ["u16", { bits: 16n, signed: false }],
  ["u32", { bits: 32n, signed: false }],
  ["u64", UNSIGNED_64],
  ["usize", UNSIGNED_64],
]);

/** The package's integer spelling. Absent types use the VM's i64 lane. */
export function integerType(name: string | undefined): IntegerType {
  return INTEGER_TYPES.get(name ?? "i64") ?? SIGNED_64;
}
