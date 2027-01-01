import {
  STATE_QUEUE_AUTHENTICATED_REPLAY_CHECKPOINT_SCHEMA_VERSION,
  type StateQueueAuthenticatedReplayCheckpoint,
} from "./state-queue-authenticated-replay-checkpoint.canonical-redeemer.js";
import { deriveStateQueueAuthenticatedReplayCheckpoint } from "./state-queue-authenticated-replay-checkpoint.derive-state-queue-authenticated-replay-checkpoint.js";
import {
  parseStateQueueAuthenticatedTransition,
  parseStateQueueCorrectionLockWitness,
  parseStateQueueTransitionDelta,
} from "./state-queue-correction-transition.js";
import {
  exactRecord,
  HEX_32,
  type Json,
  stableJson,
} from "./state-queue-correction-transition.state-queue-correction-lock-witness.js";

export const parseStateQueueAuthenticatedReplayCheckpoint = (
  input: unknown,
): StateQueueAuthenticatedReplayCheckpoint | null => {
  const record = exactRecord(input, [
    "schemaVersion",
    "hubOraclePolicyId",
    "stateQueuePolicyId",
    "transactionHash",
    "blockHash",
    "slot",
    "blockNo",
    "transactionIndex",
    "chainPointId",
    "finalityDepth",
    "checkpointKind",
    "mintPolicyIds",
    "stateQueueMintRedeemer",
    "spentInputOutRefs",
    "referenceInputOutRefs",
    "correctionLockWitness",
    "queueDelta",
    "terminalTransition",
    "checkpointDigest",
  ]);
  const mint =
    record?.stateQueueMintRedeemer === null
      ? null
      : exactRecord(record?.stateQueueMintRedeemer, [
          "purpose",
          "index",
          "cborHex",
        ]);
  const queueDelta = parseStateQueueTransitionDelta(record?.queueDelta);
  const terminal =
    record?.terminalTransition === null
      ? null
      : parseStateQueueAuthenticatedTransition(record?.terminalTransition);
  const correctionLockWitness = parseStateQueueCorrectionLockWitness(
    record?.correctionLockWitness,
  );
  if (
    record === null ||
    record.schemaVersion !==
      STATE_QUEUE_AUTHENTICATED_REPLAY_CHECKPOINT_SCHEMA_VERSION ||
    typeof record.hubOraclePolicyId !== "string" ||
    typeof record.stateQueuePolicyId !== "string" ||
    typeof record.transactionHash !== "string" ||
    typeof record.blockHash !== "string" ||
    typeof record.slot !== "string" ||
    typeof record.blockNo !== "string" ||
    typeof record.transactionIndex !== "string" ||
    typeof record.chainPointId !== "string" ||
    typeof record.finalityDepth !== "string" ||
    !Array.isArray(record.mintPolicyIds) ||
    record.mintPolicyIds.some((value) => typeof value !== "string") ||
    !Array.isArray(record.spentInputOutRefs) ||
    record.spentInputOutRefs.some((value) => typeof value !== "string") ||
    !Array.isArray(record.referenceInputOutRefs) ||
    record.referenceInputOutRefs.some((value) => typeof value !== "string") ||
    correctionLockWitness === null ||
    queueDelta === null ||
    (record.stateQueueMintRedeemer !== null && mint === null) ||
    (record.terminalTransition !== null && terminal === null) ||
    (mint !== null &&
      (typeof mint.purpose !== "string" ||
        typeof mint.index !== "string" ||
        typeof mint.cborHex !== "string")) ||
    typeof record.checkpointDigest !== "string" ||
    !HEX_32.test(record.checkpointDigest)
  ) {
    return null;
  }
  const derived = deriveStateQueueAuthenticatedReplayCheckpoint({
    hubOraclePolicyId: record.hubOraclePolicyId,
    stateQueuePolicyId: record.stateQueuePolicyId,
    transactionHash: record.transactionHash,
    blockHash: record.blockHash,
    slot: record.slot,
    blockNo: record.blockNo,
    transactionIndex: record.transactionIndex,
    chainPointId: record.chainPointId,
    finalityDepth: record.finalityDepth,
    mintPolicyIds: record.mintPolicyIds as string[],
    redeemers:
      mint === null
        ? []
        : [
            {
              purpose: mint.purpose as string,
              index: mint.index as string,
              cborHex: mint.cborHex as string,
            },
          ],
    spentInputOutRefs: record.spentInputOutRefs as string[],
    referenceInputOutRefs: record.referenceInputOutRefs as string[],
    correctionLockWitness,
    queueDelta,
  });
  return derived !== null &&
    derived.checkpointKind === record.checkpointKind &&
    derived.checkpointDigest === record.checkpointDigest &&
    stableJson(derived.terminalTransition as unknown as Json) ===
      stableJson(terminal as unknown as Json)
    ? derived
    : null;
};
