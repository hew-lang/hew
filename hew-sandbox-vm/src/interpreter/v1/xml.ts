/** Each VM execution has its own XML owners and last parse diagnostic. */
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

export class XmlHandles {
  private nextId = 1n;
  private readonly nodes = new Map<bigint, XmlNode>();
  lastError = "";

  private retain(node: XmlNode | undefined): bigint {
    if (!node) return 0n;
    const id = this.nextId++;
    this.nodes.set(id, node);
    return id;
  }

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

  node(id: bigint): XmlNode | undefined {
    return this.nodes.get(id);
  }

  child(id: bigint, index: number): bigint {
    return this.retain(this.node(id)?.child(index));
  }

  close(id: bigint): void {
    const node = this.node(id);
    if (node && this.nodes.delete(id)) node.free();
  }

  retire(): void {
    for (const id of this.nodes.keys()) this.close(id);
  }
}
