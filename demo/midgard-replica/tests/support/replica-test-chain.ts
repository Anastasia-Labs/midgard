import type {
  ReplicaAppliedBlock,
  ReplicaRollbackEvent,
  ReplicaSnapshotBootstrapEvent,
} from "../../src/landed-tip-replay.js";

/** Minimal in-memory projection + undo log matching mg-node's rollback contract. */
export const createProjectedState = () => {
  const liveUtxos = new Map<string, Buffer>();
  const undo = new Map<
    string,
    {
      readonly restored: readonly [string, Buffer][];
      readonly removed: readonly string[];
    }
  >();
  return {
    liveUtxos,
    onSnapshotBootstrapped: async (event: ReplicaSnapshotBootstrapEvent) => {
      liveUtxos.clear();
      undo.clear();
      for await (const { outRef, output } of event.ledger.entries()) {
        liveUtxos.set(outRef.toString("hex"), Buffer.from(output));
      }
    },
    onBlockApplied: (block: ReplicaAppliedBlock) => {
      const restored: [string, Buffer][] = [];
      for (const outRef of block.spent) {
        const previous = liveUtxos.get(outRef);
        if (previous !== undefined) restored.push([outRef, previous]);
        liveUtxos.delete(outRef);
      }
      const removed: string[] = [];
      for (const [outRef, output] of block.produced) {
        liveUtxos.set(outRef, output);
        removed.push(outRef);
      }
      undo.set(block.headerHash, { restored, removed });
    },
    onRollback: (event: ReplicaRollbackEvent) => {
      for (const headerHash of event.rolledBackHeaders) {
        const entry = undo.get(headerHash);
        if (entry === undefined)
          throw new Error(`missing undo for ${headerHash}`);
        for (const outRef of entry.removed) liveUtxos.delete(outRef);
        for (const [outRef, output] of entry.restored)
          liveUtxos.set(outRef, output);
        undo.delete(headerHash);
      }
    },
  };
};

export const sortedHexMap = (map: ReadonlyMap<string, Buffer>) =>
  [...map.entries()]
    .map(([key, value]): [string, string] => [key, value.toString("hex")])
    .sort(([a], [b]) => (a < b ? -1 : a > b ? 1 : 0));
