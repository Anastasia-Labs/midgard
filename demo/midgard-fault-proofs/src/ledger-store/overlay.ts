import type { NodeHash, OutRefHex, StoredNode } from "./storage.js";

/**
 * Nodes and outputs created in memory by `apply` or `admit`, one layer over
 * the layers of the ledgers before. A layer is never changed once built:
 * several ledgers may share it.
 */
export type Overlay = {
  readonly nodes: ReadonlyMap<NodeHash, StoredNode>;
  readonly outputs: ReadonlyMap<OutRefHex, Buffer>;
  readonly parent: Overlay | undefined;
  /** The layer's records: its nodes plus its outputs. */
  readonly size: number;
};

/**
 * Binary-counter merge over `parent` so lookups traverse O(log N) layers.
 */
export const overlayOver = (
  parent: Overlay | undefined,
  nodes: ReadonlyMap<NodeHash, StoredNode>,
  outputs: ReadonlyMap<OutRefHex, Buffer>,
): Overlay | undefined => {
  if (nodes.size === 0 && outputs.size === 0) return parent;
  let layer: Overlay = {
    nodes,
    outputs,
    parent,
    size: nodes.size + outputs.size,
  };
  while (layer.parent !== undefined && layer.parent.size < 2 * layer.size) {
    const below: Overlay = layer.parent;
    const merged = {
      nodes: new Map([...below.nodes, ...layer.nodes]),
      outputs: new Map([...below.outputs, ...layer.outputs]),
    };
    layer = {
      ...merged,
      parent: below.parent,
      size: merged.nodes.size + merged.outputs.size,
    };
  }
  return layer;
};

export const overlayNode = (
  overlay: Overlay | undefined,
  hash: NodeHash,
): StoredNode | undefined => {
  for (let layer = overlay; layer !== undefined; layer = layer.parent) {
    const node = layer.nodes.get(hash);
    if (node !== undefined) return node;
  }
  return undefined;
};

export const overlayOutput = (
  overlay: Overlay | undefined,
  outRef: OutRefHex,
): Buffer | undefined => {
  for (let layer = overlay; layer !== undefined; layer = layer.parent) {
    const output = layer.outputs.get(outRef);
    if (output !== undefined) return output;
  }
  return undefined;
};
