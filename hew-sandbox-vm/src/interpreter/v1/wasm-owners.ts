/** Wasm objects belong to one VM run. Explicit close and retirement share
 * the same release, even when the run ends at a budget boundary. */
export class WasmOwners<T extends { free(): void }> {
  private nextId = 1n;
  private readonly owners = new Map<bigint, T>();

  retain(owner: T | undefined): bigint {
    if (!owner) return 0n;
    const id = this.nextId++;
    this.owners.set(id, owner);
    return id;
  }

  get(id: bigint): T | undefined {
    return this.owners.get(id);
  }

  close(id: bigint): void {
    const owner = this.get(id);
    if (owner && this.owners.delete(id)) owner.free();
  }

  retire(): void {
    for (const id of this.owners.keys()) this.close(id);
  }
}

export interface ProtoMessage {
  setVarint(number: number, value: bigint): void;
  varint(number: number, fallback: bigint): bigint;
  setString(number: number, value: string): void;
  /** The message's charged size once `number` holds this varint. */
  bytesAfterVarint(number: number): bigint;
  /** The message's charged size once `number` holds this string. */
  bytesAfterString(number: number, value: string): bigint;
  string(number: number): string;
  has(number: number): boolean;
  free(): void;
}
