import {
  ACTIVE_OPERATOR_NODE_ASSET_NAME_PREFIX,
  getHeaderFromStateQueueDatum,
  hashBlockHeader,
  type LinkedListNodeView,
  SchedulerDatum,
  STATE_QUEUE_NODE_ASSET_NAME_PREFIX,
} from "@al-ft/midgard-sdk/core";
import {
  fetchConfirmedStateUTxOProgram,
  fetchStateQueueNodeByHeaderHashProgram,
  STATE_QUEUE_ROOT_ASSET_NAME,
  type StateQueueRemoveReferenceScriptUTxOs,
  type StateQueueUTxO,
} from "@al-ft/midgard-sdk/state-queue";
import {
  Data,
  type LucidEvolution,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { type ContractDeploymentInfo } from "./inspect-contracts.js";
import { requireDeploymentReferenceScript } from "./remove-fraudulent-block.assemble-removal-contracts.js";
import {
  type ReferenceScriptName,
  REMOVE_FRAUDULENT_BLOCK_REFERENCE_SCRIPT_NAMES,
  STATE_QUEUE_REMOVE_REFERENCE_SCRIPT_NAMES,
} from "./remove-fraudulent-block.assert-exact-fraud-slash-lovelace-conservation.js";
import { type StateQueueTopology } from "./remove-fraudulent-block.remove-fraudulent-block-explicit-category.js";
import { outRefLabel } from "./runtime.js";

export const resolveReferenceScripts = async ({
  lucid,
  deploymentInfo,
  requireReferenceScripts,
}: {
  readonly lucid: LucidEvolution;
  readonly deploymentInfo: ContractDeploymentInfo;
  readonly requireReferenceScripts: boolean;
}): Promise<
  StateQueueRemoveReferenceScriptUTxOs & {
    readonly stateQueueFraudRemovalWithdraw: UTxO;
  }
> => {
  const stateQueueFraudRemovalWithdraw = await requireDeploymentReferenceScript(
    {
      lucid,
      deploymentInfo,
      name: "stateQueueFraudRemovalWithdraw",
    },
  );
  if (!requireReferenceScripts) {
    return { stateQueueFraudRemovalWithdraw };
  }
  const [
    correctionLockSpend,
    stateQueueSpend,
    stateQueueMint,
    activeOperatorsSpend,
    activeOperatorsMint,
    retiredOperatorsSpend,
    retiredOperatorsMint,
    schedulerSpend,
  ] = await Promise.all(
    STATE_QUEUE_REMOVE_REFERENCE_SCRIPT_NAMES.map((name) =>
      requireDeploymentReferenceScript({ lucid, deploymentInfo, name }),
    ),
  );
  return {
    stateQueueFraudRemovalWithdraw,
    correctionLockSpend,
    stateQueueSpend,
    stateQueueMint,
    activeOperatorsSpend,
    activeOperatorsMint,
    retiredOperatorsSpend,
    retiredOperatorsMint,
    schedulerSpend,
  };
};

export const referenceScriptOutRefs = (
  referenceScripts:
    | (StateQueueRemoveReferenceScriptUTxOs & {
        readonly stateQueueFraudRemovalWithdraw: UTxO;
      })
    | undefined,
): Readonly<Record<ReferenceScriptName, string | null>> =>
  Object.fromEntries(
    REMOVE_FRAUDULENT_BLOCK_REFERENCE_SCRIPT_NAMES.map((name) => {
      const utxo = referenceScripts?.[name];
      return [name, utxo === undefined ? null : outRefLabel(utxo)] as const;
    }),
  ) as Readonly<Record<ReferenceScriptName, string | null>>;

type SchedulerDatumValue =
  | "NoActiveOperators"
  | {
      readonly ActiveOperator: {
        readonly operator: string;
        readonly start_time: bigint;
      };
    };

export const decodeSchedulerDatum = (
  schedulerUtxo: UTxO,
): SchedulerDatumValue => {
  if (schedulerUtxo.datum == null) {
    throw new Error(
      `Scheduler UTxO ${outRefLabel(schedulerUtxo)} is missing datum.`,
    );
  }
  return Data.from(schedulerUtxo.datum, SchedulerDatum) as SchedulerDatumValue;
};

export const nodeKeyValue = (
  nodeKey: LinkedListNodeView["key"],
): string | null => (nodeKey === "Empty" ? null : nodeKey.Key.key);

export const nextKeyValue = (nodeView: LinkedListNodeView): string | null =>
  nodeView.next === "Empty" ? null : nodeView.next.Key.key;

export const compareHexByteStrings = (left: string, right: string): number =>
  Buffer.from(left, "hex").compare(Buffer.from(right, "hex"));

export const requireStateQueueHeaderHash = async (
  stateQueueNode: StateQueueUTxO,
): Promise<string> => {
  if (stateQueueNode.datum.key === "Empty") {
    throw new Error(
      `State-queue UTxO ${outRefLabel(stateQueueNode.utxo)} is the confirmed-state root, not a block node.`,
    );
  }
  if (
    !stateQueueNode.assetName.startsWith(STATE_QUEUE_NODE_ASSET_NAME_PREFIX)
  ) {
    throw new Error(
      `State-queue block ${outRefLabel(stateQueueNode.utxo)} has unexpected asset name ${stateQueueNode.assetName}.`,
    );
  }
  const assetHeaderHash = stateQueueNode.assetName.slice(
    STATE_QUEUE_NODE_ASSET_NAME_PREFIX.length,
  );
  if (stateQueueNode.datum.key.Key.key !== assetHeaderHash) {
    throw new Error(
      `State-queue block ${outRefLabel(stateQueueNode.utxo)} has key ${stateQueueNode.datum.key.Key.key} but asset header hash ${assetHeaderHash}.`,
    );
  }
  const header = await Effect.runPromise(
    getHeaderFromStateQueueDatum(stateQueueNode.datum),
  );
  const computedHeaderHash = await Effect.runPromise(hashBlockHeader(header));
  if (computedHeaderHash !== assetHeaderHash) {
    throw new Error(
      `State-queue block datum hash mismatch for ${outRefLabel(stateQueueNode.utxo)}: asset=${assetHeaderHash}, computed=${computedHeaderHash}.`,
    );
  }
  return assetHeaderHash;
};

export type StateQueueTargetNeighborhood = Readonly<{
  root: StateQueueUTxO;
  target: StateQueueUTxO | undefined;
  predecessor: StateQueueUTxO | undefined;
  successor: StateQueueUTxO | undefined;
}>;

/**
 * Targeted O(1) lookup of the state-queue root, target block node, and its
 * immediate successor (or predecessor when removing the tail) using
 * `utxosAtWithUnit`, without scanning `stateQueueAddress`.
 */
export const loadStateQueueTargetNeighborhood = async ({
  lucid,
  stateQueueAddress,
  stateQueuePolicyId,
  headerHash,
}: {
  readonly lucid: LucidEvolution;
  readonly stateQueueAddress: string;
  readonly stateQueuePolicyId: string;
  readonly headerHash: string;
}): Promise<StateQueueTargetNeighborhood> => {
  const config = { stateQueueAddress, stateQueuePolicyId };
  const [confirmed, target] = await Promise.all([
    Effect.runPromise(fetchConfirmedStateUTxOProgram(lucid, config)),
    Effect.runPromise(
      fetchStateQueueNodeByHeaderHashProgram(lucid, config, headerHash),
    ),
  ]);
  const root = confirmed.utxo;
  if (root.assetName !== STATE_QUEUE_ROOT_ASSET_NAME) {
    throw new Error(
      `State-queue root ${outRefLabel(root.utxo)} has unexpected asset name ${root.assetName}.`,
    );
  }
  if (target === undefined) {
    return {
      root,
      target: undefined,
      predecessor: undefined,
      successor: undefined,
    };
  }
  await requireStateQueueHeaderHash(target);
  const successorKey = nextKeyValue(target.datum);
  if (successorKey !== null) {
    const successor = await Effect.runPromise(
      fetchStateQueueNodeByHeaderHashProgram(lucid, config, successorKey),
    );
    if (successor === undefined) {
      throw new Error(
        `State queue block ${headerHash} points to missing block ${successorKey}.`,
      );
    }
    await requireStateQueueHeaderHash(successor);
    return { root, target, predecessor: undefined, successor };
  }
  if (nextKeyValue(root.datum) === headerHash) {
    return { root, target, predecessor: root, successor: undefined };
  }
  const targetHeader = await Effect.runPromise(
    getHeaderFromStateQueueDatum(target.datum),
  );
  const candidate = await Effect.runPromise(
    fetchStateQueueNodeByHeaderHashProgram(
      lucid,
      config,
      targetHeader.prevHeaderHash,
    ),
  );
  if (candidate !== undefined && nextKeyValue(candidate.datum) === headerHash) {
    await requireStateQueueHeaderHash(candidate);
    return { root, target, predecessor: candidate, successor: undefined };
  }
  return { root, target, predecessor: undefined, successor: undefined };
};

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

export const activeOperatorUnit = (
  policyId: string,
  operator: string,
): string =>
  toUnit(policyId, ACTIVE_OPERATOR_NODE_ASSET_NAME_PREFIX + operator);

const isOperatorListUnit = ({
  unit,
  policyId,
  rootAssetName,
  nodeAssetNamePrefix,
}: {
  readonly unit: string;
  readonly policyId: string;
  readonly rootAssetName: string;
  readonly nodeAssetNamePrefix: string;
}): boolean =>
  unit.startsWith(policyId) &&
  (unit.slice(policyId.length) === rootAssetName ||
    unit.slice(policyId.length).startsWith(nodeAssetNamePrefix));

export const hasOperatorListToken = ({
  utxo,
  policyId,
  rootAssetName,
  nodeAssetNamePrefix,
}: {
  readonly utxo: UTxO;
  readonly policyId: string;
  readonly rootAssetName: string;
  readonly nodeAssetNamePrefix: string;
}): boolean =>
  Object.entries(utxo.assets).some(
    ([unit, quantity]) =>
      quantity === 1n &&
      isOperatorListUnit({
        unit,
        policyId,
        rootAssetName,
        nodeAssetNamePrefix,
      }),
  );
