import { Data } from "@lucid-evolution/lucid";

import {
  StateQueueRedeemer,
  type StateQueueRedeemer as StateQueueRedeemerType,
} from "./state-queue.js";
import {
  type StateQueueAuthenticatedTransition,
  type StateQueueCorrectionLockWitness,
  type StateQueueTransitionDelta,
  type StateQueueTransitionRedeemer,
} from "./state-queue-correction-transition.js";
import { isCanonicalStateQueueRedeemerCbor } from "./state-queue-correction-transition.parse-state-queue-correction-lock-witness.js";

export const STATE_QUEUE_AUTHENTICATED_REPLAY_CHECKPOINT_SCHEMA_VERSION =
  "midgard-state-queue-authenticated-replay-checkpoint-v1" as const;

export type StateQueueAuthenticatedReplayCheckpointKind =
  | "init"
  | "deinit"
  | "append"
  | "datum_update"
  | "merge"
  | "fraud_removal"
  | "timeout_correction";

export type StateQueueAuthenticatedReplayCheckpoint = Readonly<{
  schemaVersion: typeof STATE_QUEUE_AUTHENTICATED_REPLAY_CHECKPOINT_SCHEMA_VERSION;
  hubOraclePolicyId: string;
  stateQueuePolicyId: string;
  transactionHash: string;
  blockHash: string;
  slot: string;
  blockNo: string;
  transactionIndex: string;
  chainPointId: string;
  finalityDepth: string;
  checkpointKind: StateQueueAuthenticatedReplayCheckpointKind;
  mintPolicyIds: readonly string[];
  stateQueueMintRedeemer: StateQueueTransitionRedeemer | null;
  spentInputOutRefs: readonly string[];
  referenceInputOutRefs: readonly string[];
  correctionLockWitness: StateQueueCorrectionLockWitness;
  queueDelta: StateQueueTransitionDelta;
  terminalTransition: StateQueueAuthenticatedTransition | null;
  checkpointDigest: string;
}>;

export type DeriveStateQueueAuthenticatedReplayCheckpointInput = Readonly<{
  hubOraclePolicyId: string;
  stateQueuePolicyId: string;
  transactionHash: string;
  blockHash: string;
  slot: string;
  blockNo: string;
  transactionIndex: string;
  chainPointId: string;
  finalityDepth: string;
  mintPolicyIds: readonly string[];
  redeemers: readonly StateQueueTransitionRedeemer[];
  spentInputOutRefs: readonly string[];
  referenceInputOutRefs: readonly string[];
  correctionLockWitness: StateQueueCorrectionLockWitness;
  queueDelta: StateQueueTransitionDelta;
}>;

export const canonicalRedeemer = (
  input: DeriveStateQueueAuthenticatedReplayCheckpointInput,
): {
  redeemer: StateQueueTransitionRedeemer;
  decoded: StateQueueRedeemerType;
} | null => {
  const policyIndex = input.mintPolicyIds.indexOf(input.stateQueuePolicyId);
  const matches = input.redeemers.filter(
    ({ purpose, index }) =>
      purpose === "mint" && index === policyIndex.toString(),
  );
  if (policyIndex < 0 || matches.length !== 1) return null;
  const redeemer = matches[0]!;
  try {
    const decoded = Data.from(
      redeemer.cborHex,
      StateQueueRedeemer,
    ) as StateQueueRedeemerType;
    if (!isCanonicalStateQueueRedeemerCbor(redeemer.cborHex, decoded)) {
      return null;
    }
    return { redeemer, decoded };
  } catch {
    return null;
  }
};
