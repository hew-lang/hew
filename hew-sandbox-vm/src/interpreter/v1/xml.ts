import { WasmOwners } from "./wasm-owners.js";

export interface XmlNode {
  serialize(): string;
  tag(): string;
  attribute(name: string): string;
  childCount(): number;
  child(index: number): XmlNode | undefined;
  text(): string;
  isElement(): boolean;
  free(): void;
}

/** The last diagnostic belongs to the run that attempted the parse. */
export class XmlHandles extends WasmOwners<XmlNode> {
  lastError = "";

  parse(parse: (source: string) => XmlNode, source: string): bigint {
    this.lastError = "";
    try {
      return this.retain(parse(source));
    } catch (error) {
      // The binding returns the parser's diagnostic as a string. A host
      // failure is distinct from malformed user input.
      if (typeof error !== "string") throw error;
      this.lastError = error;
      return 0n;
    }
  }

  child(id: bigint, index: number): bigint {
    return this.retain(this.get(id)?.child(index));
  }
}
