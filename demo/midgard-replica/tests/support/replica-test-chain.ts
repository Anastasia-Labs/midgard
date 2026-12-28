import { deploymentDaRetentionDays } from "@al-ft/midgard-core/da-transport";
import { DEPLOYMENT_PROFILES } from "@al-ft/midgard-core/deployment-profile";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import {
  daRetentionPruneDecision,
  type RetentionQueueReference,
} from "@al-ft/midgard-core/retention-window";

import type {
  ReplicaAppliedBlock,
  ReplicaCanonicalChainState,
  ReplicaChainSource,
  ReplicaRollbackEvent,
  ReplicaSnapshotBootstrapEvent,
} from "../../src/landed-tip-replay.js";
import type { BuiltTestBlock } from "./test-block-builder.js";

/** DA still served after a public Preprod sweep, with final merge history. */
export const retainedPreprodPayloads = (
  nowMs: number,
  ...blocks: readonly [BuiltTestBlock, RetentionQueueReference][]
) => {
  const retentionDays = deploymentDaRetentionDays(
    DEPLOYMENT_PROFILES["preprod-public"],
  );
  const payloads = new Map<string, Buffer>();
  for (const [block, queueReference] of blocks) {
    const { decision } = daRetentionPruneDecision({
      nowMs,
      retentionDays,
      blockTimeMs: Number(block.header.endTime),
      headerStatus: queueReference === "live_in_queue" ? "attested" : "merged",
      queueReference,
      terminalRecoveryFinal: true,
    });
    if (decision === "retain")
      payloads.set(block.headerHash, block.payloadEnvelopeCbor);
  }
  return payloads;
};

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

export const testChainSource = (
  blocks: ReadonlyMap<string, BuiltTestBlock>,
  getState: () => ReplicaCanonicalChainState,
  epoch: () => number = () => 0,
): ReplicaChainSource => ({
  epoch,
  readCanonicalState: async () => getState(),
  protocolFees: async () => ({ minFeeA: 0n, minFeeB: 0n }),
  headerAt: async (hash) => blocks.get(hash)?.header,
  payloadAt: async (hash) => blocks.get(hash)?.payloadEnvelopeCbor,
  materialFor: async ({ headerHash }) => blocks.get(headerHash)!.material,
  l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
});
