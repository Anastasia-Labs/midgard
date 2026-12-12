import {
  fetchConfirmedStateUTxOProgram,
  fetchStateQueueNodeByHeaderHashProgram,
  STATE_QUEUE_ROOT_ASSET_NAME,
  type StateQueueUTxO,
} from "@al-ft/midgard-sdk/state-queue";
import { type LucidEvolution } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  nextKeyValue,
  nodeKeyValue,
  requireStateQueueHeaderHash,
} from "../../src/remove-fraudulent-block.load-state-queue-topology.js";
import { type StateQueueTopology } from "../../src/remove-fraudulent-block.remove-fraudulent-block-explicit-category.js";
import { outRefLabel } from "../../src/runtime.js";

/**
 * Test-only full linked-list walk of the state queue from root to tail.
 * Production removal code uses `loadStateQueueTargetNeighborhood` (O(1) targeted lookups).
 */
export const loadStateQueueTopology = async ({
  lucid,
  stateQueueAddress,
  stateQueuePolicyId,
}: {
  readonly lucid: LucidEvolution;
  readonly stateQueueAddress: string;
  readonly stateQueuePolicyId: string;
}): Promise<StateQueueTopology> => {
  const config = { stateQueueAddress, stateQueuePolicyId };
  const confirmed = await Effect.runPromise(
    fetchConfirmedStateUTxOProgram(lucid, config),
  );
  const root = confirmed.utxo;
  if (root.assetName !== STATE_QUEUE_ROOT_ASSET_NAME) {
    throw new Error(
      `State-queue root ${outRefLabel(root.utxo)} has unexpected asset name ${root.assetName}.`,
    );
  }

  const ordered: StateQueueUTxO[] = [root];
  const nodeByHeaderHash = new Map<string, StateQueueUTxO>();
  const predecessorByHeaderHash = new Map<string, StateQueueUTxO>();
  const successorByHeaderHash = new Map<string, StateQueueUTxO>();
  const visited = new Set<string>();
  let predecessor = root;
  let currentKey = nextKeyValue(root.datum);
  while (currentKey !== null) {
    if (visited.has(currentKey)) {
      throw new Error(`State queue contains a cycle at ${currentKey}.`);
    }
    visited.add(currentKey);
    const current = await Effect.runPromise(
      fetchStateQueueNodeByHeaderHashProgram(lucid, config, currentKey),
    );
    if (current === undefined) {
      throw new Error(`State queue points to missing block ${currentKey}.`);
    }
    const headerHash = await requireStateQueueHeaderHash(current);
    nodeByHeaderHash.set(headerHash, current);
    ordered.push(current);
    predecessorByHeaderHash.set(currentKey, predecessor);
    if (predecessor !== root) {
      const predKey = nodeKeyValue(predecessor.datum.key);
      if (predKey !== null) {
        successorByHeaderHash.set(predKey, current);
      }
    }
    predecessor = current;
    currentKey = nextKeyValue(current.datum);
  }

  return {
    root,
    ordered,
    nodeByHeaderHash,
    predecessorByHeaderHash,
    successorByHeaderHash,
  };
};
