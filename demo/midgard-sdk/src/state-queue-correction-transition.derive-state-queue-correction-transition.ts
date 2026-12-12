import type { CorrectionLockDatum } from "./correction-lock.js";
import { type StateQueueRedeemer as StateQueueRedeemerType } from "./state-queue.js";
import {
  decodeStateQueueMintRedeemer,
  outputReferenceLabel,
  parseStateQueueTransitionDelta,
  timeoutRemoval,
} from "./state-queue-correction-transition.parse-state-queue-correction-lock-witness.js";
import {
  type DeriveStateQueueCorrectionTransitionInput,
  digest,
  HEX_28,
  HEX_32,
  type Json,
  NATURAL,
  OUT_REF,
  stableJson,
  STATE_QUEUE_CORRECTION_TRANSITION_SCHEMA_VERSION,
  type StateQueueCorrectionLockWitness,
  type StateQueueCorrectionTransition,
  withoutDigest,
} from "./state-queue-correction-transition.state-queue-correction-lock-witness.js";

export const deriveStateQueueCorrectionTransition = (
  input: DeriveStateQueueCorrectionTransitionInput,
): StateQueueCorrectionTransition | null => {
  const delta = parseStateQueueTransitionDelta(input.queueDelta);
  if (
    !HEX_28.test(input.hubOraclePolicyId) ||
    !HEX_28.test(input.stateQueuePolicyId) ||
    !HEX_32.test(input.transactionHash) ||
    !HEX_32.test(input.blockHash) ||
    !HEX_32.test(input.chainPointId) ||
    !NATURAL.test(input.slot) ||
    !NATURAL.test(input.blockNo) ||
    !NATURAL.test(input.finalityDepth) ||
    BigInt(input.finalityDepth) === 0n ||
    delta === null ||
    input.spentInputOutRefs.some((outRef) => !OUT_REF.test(outRef)) ||
    new Set(input.spentInputOutRefs).size !== input.spentInputOutRefs.length
  ) {
    return null;
  }
  const decoded = decodeStateQueueMintRedeemer(input);
  if (
    decoded === null ||
    typeof decoded !== "object" ||
    !("RemoveUnavailableBlockAfterTimeout" in decoded)
  ) {
    return null;
  }
  const timeout = timeoutRemoval(decoded);
  if (timeout === null) return null;
  const removalApproach = timeout.name;
  if (
    delta.previousLength < 2 ||
    delta.nextLength !== delta.previousLength - 1 ||
    delta.consumedNodes.length !== 2 ||
    delta.producedNodes.length !== 1
  ) {
    return null;
  }
  const [anchor, removed] = delta.consumedNodes;
  const continued = delta.producedNodes[0]!;
  const removedHeaderHash = removed!.headerHash;
  if (removedHeaderHash === null) {
    return null;
  }
  const spent = new Set(input.spentInputOutRefs);
  const timedOutHeaderHash = timeout.target;
  const exactTopology =
    spent.has(anchor!.outRef) &&
    spent.has(removed!.outRef) &&
    continued.headerHash === anchor!.headerHash &&
    continued.nextHeaderHash === removed!.nextHeaderHash &&
    outputReferenceLabel(timeout.anchor) === anchor!.outRef &&
    continued.outRef ===
      `${input.transactionHash}#${timeout.outputIndex.toString()}` &&
    (timeout.prune
      ? anchor!.headerHash === timedOutHeaderHash
      : removedHeaderHash === timedOutHeaderHash &&
        removed!.nextHeaderHash === null);
  if (!exactTopology) {
    return null;
  }
  const consumedQueueOutRefs = [anchor!.outRef, removed!.outRef].sort();
  const continuedQueueOutRefs = [
    {
      headerHash: anchor!.headerHash,
      consumedOutRef: anchor!.outRef,
      producedOutRef: continued.outRef,
    },
  ];
  const removedHeaderHashes = [removedHeaderHash];
  const canonical = {
    schemaVersion: STATE_QUEUE_CORRECTION_TRANSITION_SCHEMA_VERSION,
    hubOraclePolicyId: input.hubOraclePolicyId,
    stateQueuePolicyId: input.stateQueuePolicyId,
    transactionHash: input.transactionHash,
    blockHash: input.blockHash,
    slot: input.slot,
    blockNo: input.blockNo,
    chainPointId: input.chainPointId,
    finalityDepth: input.finalityDepth,
    timedOutHeaderHash,
    removalApproach,
    consumedQueueOutRefs,
    continuedQueueOutRefs,
    removedHeaderHashes,
  } satisfies Omit<StateQueueCorrectionTransition, "transitionDigest">;
  return Object.freeze({
    ...canonical,
    transitionDigest: digest(withoutDigest(canonical)),
  });
};

export const correctionLockWitnessMatchesTransition = ({
  decoded,
  witness,
  spentInputOutRefs,
  referenceInputOutRefs,
  transactionHash,
}: {
  readonly decoded: StateQueueRedeemerType;
  readonly witness: StateQueueCorrectionLockWitness;
  readonly spentInputOutRefs: readonly string[];
  readonly referenceInputOutRefs: readonly string[];
  readonly transactionHash: string;
}): boolean => {
  if (
    typeof decoded === "object" &&
    decoded !== null &&
    "MergeToConfirmedStateV1" in decoded
  ) {
    return (
      witness.kind === "idle_reference" &&
      witness.datum === "Idle" &&
      referenceInputOutRefs.includes(witness.referenceOutRef) &&
      !spentInputOutRefs.includes(witness.referenceOutRef)
    );
  }
  if (
    witness.kind !== "correction_transition" ||
    !spentInputOutRefs.includes(witness.consumedOutRef) ||
    witness.continuedOutRef === witness.consumedOutRef ||
    !witness.continuedOutRef.startsWith(`${transactionHash}#`)
  ) {
    return false;
  }
  let terminal: boolean;
  let targetHeaderHash: string;
  let identityMatches: boolean;
  if (
    typeof decoded === "object" &&
    decoded !== null &&
    "RemoveUnavailableBlockAfterTimeout" in decoded
  ) {
    const timeout = decoded.RemoveUnavailableBlockAfterTimeout;
    terminal = "RemoveLastUnavailableBlock" in timeout.removal_approach;
    targetHeaderHash = timeout.unavailable_header_hash;
    identityMatches =
      typeof witness.correctionIdentity === "object" &&
      witness.correctionIdentity !== null &&
      "AvailabilityChallenge" in witness.correctionIdentity &&
      witness.correctionIdentity.AvailabilityChallenge.challenge_asset_name ===
        timeout.challenge_asset_name;
  } else if (
    typeof decoded === "object" &&
    decoded !== null &&
    "RemoveFraudulentBlockHeader" in decoded
  ) {
    const removal = decoded.RemoveFraudulentBlockHeader;
    terminal = "RemoveLastFraudulentBlock" in removal.block_removal_approach;
    targetHeaderHash = removal.fraudulent_blocks_header_hash;
    identityMatches =
      typeof witness.correctionIdentity === "object" &&
      witness.correctionIdentity !== null &&
      "FraudProof" in witness.correctionIdentity &&
      witness.correctionIdentity.FraudProof.fraud_proof_asset_name.slice(8) ===
        targetHeaderHash;
  } else {
    return false;
  }
  if (witness.targetHeaderHash !== targetHeaderHash || !identityMatches) {
    return false;
  }
  const expectedLocked: CorrectionLockDatum = {
    Locked: {
      target_header_hash: targetHeaderHash,
      correction_identity: witness.correctionIdentity,
    },
  };
  return (
    (witness.previousDatum === "Idle" ||
      stableJson(witness.previousDatum as unknown as Json) ===
        stableJson(expectedLocked as unknown as Json)) &&
    (terminal
      ? witness.nextDatum === "Idle"
      : stableJson(witness.nextDatum as unknown as Json) ===
        stableJson(expectedLocked as unknown as Json))
  );
};
