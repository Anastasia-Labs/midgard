import {
  compareOutRefs,
  outRefLabel,
  parseOutRefLabel,
} from "@al-ft/midgard-core/out-ref";

import {
  correctionLockWitnessMatchesTransition,
  deriveStateQueueCorrectionTransition,
} from "./state-queue-correction-transition.derive-state-queue-correction-transition.js";
import {
  decodeStateQueueMintRedeemer,
  outputReferenceLabel,
  parseStateQueueCorrectionLockWitness,
  parseStateQueueTransitionDelta,
} from "./state-queue-correction-transition.parse-state-queue-correction-lock-witness.js";
import {
  type DeriveStateQueueAuthenticatedTransitionInput,
  digest,
  exactRecord,
  HEX_28,
  HEX_32,
  type Json,
  NATURAL,
  OUT_REF,
  STATE_QUEUE_AUTHENTICATED_TRANSITION_SCHEMA_VERSION,
  STATE_QUEUE_CORRECTION_TRANSITION_SCHEMA_VERSION,
  type StateQueueAuthenticatedTransition,
  type StateQueueAuthenticatedTransitionKind,
  type StateQueueCorrectionTransition,
  withoutDigest,
} from "./state-queue-correction-transition.state-queue-correction-lock-witness.js";

export const deriveStateQueueAuthenticatedTransition = (
  input: DeriveStateQueueAuthenticatedTransitionInput,
): StateQueueAuthenticatedTransition | null => {
  const delta = parseStateQueueTransitionDelta(input.queueDelta);
  if (
    !HEX_28.test(input.hubOraclePolicyId) ||
    !HEX_28.test(input.stateQueuePolicyId) ||
    !HEX_32.test(input.transactionHash) ||
    !HEX_32.test(input.blockHash) ||
    !HEX_32.test(input.chainPointId) ||
    !NATURAL.test(input.slot) ||
    !NATURAL.test(input.blockNo) ||
    !NATURAL.test(input.transactionIndex) ||
    !NATURAL.test(input.finalityDepth) ||
    BigInt(input.finalityDepth) === 0n ||
    delta === null ||
    input.spentInputOutRefs.some(
      (reference) =>
        !OUT_REF.test(reference) ||
        !Number.isSafeInteger(Number(reference.slice(65))),
    ) ||
    new Set(input.spentInputOutRefs).size !== input.spentInputOutRefs.length ||
    input.referenceInputOutRefs.some((reference) => !OUT_REF.test(reference)) ||
    new Set(input.referenceInputOutRefs).size !==
      input.referenceInputOutRefs.length
  ) {
    return null;
  }
  const correctionLockWitness = parseStateQueueCorrectionLockWitness(
    input.correctionLockWitness,
  );
  const decoded = decodeStateQueueMintRedeemer(input);
  if (
    decoded === null ||
    typeof decoded !== "object" ||
    correctionLockWitness === null ||
    !correctionLockWitnessMatchesTransition({
      decoded,
      witness: correctionLockWitness,
      spentInputOutRefs: input.spentInputOutRefs,
      referenceInputOutRefs: input.referenceInputOutRefs,
      transactionHash: input.transactionHash,
    })
  ) {
    return null;
  }
  const policyIndex = input.mintPolicyIds.indexOf(input.stateQueuePolicyId);
  const redeemer = input.redeemers.find(
    (candidate) =>
      candidate.purpose === "mint" &&
      candidate.index === policyIndex.toString(),
  );
  if (policyIndex < 0 || redeemer === undefined) return null;

  if (
    delta.previousLength < delta.consumedNodes.length ||
    delta.consumedNodes.length < 2 ||
    (delta.consumedNodes.length > 2 &&
      !("MergeToConfirmedStateV1" in decoded)) ||
    delta.producedNodes.length !== 1
  ) {
    return null;
  }
  const [anchor, removed] = delta.consumedNodes;
  const continuedNode = delta.producedNodes[0]!;
  const removedHeaderHash = removed!.headerHash;
  if (removedHeaderHash === null) return null;
  const spent = new Set(input.spentInputOutRefs);
  const removalShapeIsExact =
    delta.consumedNodes.every((node) => spent.has(node.outRef)) &&
    continuedNode.headerHash === anchor!.headerHash &&
    continuedNode.nextHeaderHash ===
      delta.consumedNodes.at(-1)!.nextHeaderHash &&
    continuedNode.outRef.startsWith(`${input.transactionHash}#`);
  if (!removalShapeIsExact) return null;

  const consumedQueueOutRefs = delta.consumedNodes
    .map((node) => node.outRef)
    .sort();
  const continuedQueueOutRefs = [
    {
      headerHash: anchor!.headerHash,
      consumedOutRef: anchor!.outRef,
      producedOutRef: continuedNode.outRef,
    },
  ];
  const removedHeaderHashes = delta.consumedNodes
    .slice(1)
    .map((node) => node.headerHash!);

  let transitionKind: StateQueueAuthenticatedTransitionKind;
  let correctionTransition: StateQueueCorrectionTransition | null = null;
  if ("RemoveUnavailableBlockAfterTimeout" in decoded) {
    correctionTransition = deriveStateQueueCorrectionTransition(input);
    if (correctionTransition === null) return null;
    transitionKind = "timeout_correction";
  } else if ("MergeToConfirmedStateV1" in decoded) {
    const merge = decoded.MergeToConfirmedStateV1;
    const indices = Buffer.from(merge.header_input_indices, "hex");
    const ledgerInputs = input.spentInputOutRefs
      .map(parseOutRefLabel)
      .sort(compareOutRefs)
      .map(outRefLabel);
    if (
      anchor!.headerHash !== null ||
      indices.length !== removedHeaderHashes.length ||
      indices.some(
        (index, i) =>
          ledgerInputs[index] !== delta.consumedNodes[i + 1]!.outRef,
      ) ||
      ledgerInputs[Number(merge.confirmed_state_input_index)] !==
        anchor!.outRef ||
      `${input.transactionHash}#${merge.confirmed_state_output_index.toString()}` !==
        continuedNode.outRef
    ) {
      return null;
    }
    transitionKind = "merge";
  } else if ("RemoveFraudulentBlockHeader" in decoded) {
    const removal = decoded.RemoveFraudulentBlockHeader;
    const exactApproach =
      "RemoveLastFraudulentBlock" in removal.block_removal_approach
        ? removed!.headerHash === removal.fraudulent_blocks_header_hash &&
          removed!.nextHeaderHash === null &&
          outputReferenceLabel(
            removal.block_removal_approach.RemoveLastFraudulentBlock
              .anchor_element_input_outref,
          ) === anchor!.outRef &&
          `${input.transactionHash}#${removal.block_removal_approach.RemoveLastFraudulentBlock.anchor_element_output_index.toString()}` ===
            continuedNode.outRef
        : anchor!.headerHash === removal.fraudulent_blocks_header_hash &&
          outputReferenceLabel(
            removal.block_removal_approach.RemoveFraudulentBlocksLink
              .fraudulent_node_input_outref,
          ) === anchor!.outRef &&
          `${input.transactionHash}#${removal.block_removal_approach.RemoveFraudulentBlocksLink.fraudulent_node_output_index.toString()}` ===
            continuedNode.outRef;
    if (!exactApproach) return null;
    transitionKind = "fraud_removal";
  } else {
    return null;
  }

  const canonical = {
    schemaVersion: STATE_QUEUE_AUTHENTICATED_TRANSITION_SCHEMA_VERSION,
    hubOraclePolicyId: input.hubOraclePolicyId,
    stateQueuePolicyId: input.stateQueuePolicyId,
    transactionHash: input.transactionHash,
    blockHash: input.blockHash,
    slot: input.slot,
    blockNo: input.blockNo,
    transactionIndex: input.transactionIndex,
    chainPointId: input.chainPointId,
    finalityDepth: input.finalityDepth,
    transitionKind,
    stateQueueMintRedeemer: redeemer,
    queueDelta: delta,
    consumedQueueOutRefs,
    continuedQueueOutRefs,
    removedHeaderHashes,
    correctionLockWitness,
    correctionTransition,
  } satisfies Omit<StateQueueAuthenticatedTransition, "transitionDigest">;
  return Object.freeze({
    ...canonical,
    transitionDigest: digest(canonical as unknown as Json),
  });
};

export const parseStateQueueCorrectionTransition = (
  value: unknown,
): StateQueueCorrectionTransition | null => {
  const record = exactRecord(value, [
    "schemaVersion",
    "hubOraclePolicyId",
    "stateQueuePolicyId",
    "transactionHash",
    "blockHash",
    "slot",
    "blockNo",
    "chainPointId",
    "finalityDepth",
    "timedOutHeaderHash",
    "removalApproach",
    "consumedQueueOutRefs",
    "continuedQueueOutRefs",
    "removedHeaderHashes",
    "transitionDigest",
  ]);
  const continued = Array.isArray(record?.continuedQueueOutRefs)
    ? record.continuedQueueOutRefs.map((value) =>
        exactRecord(value, ["headerHash", "consumedOutRef", "producedOutRef"]),
      )
    : null;
  if (
    record === null ||
    record.schemaVersion !== STATE_QUEUE_CORRECTION_TRANSITION_SCHEMA_VERSION ||
    !HEX_28.test(record.hubOraclePolicyId as string) ||
    !HEX_28.test(record.stateQueuePolicyId as string) ||
    !HEX_32.test(record.transactionHash as string) ||
    !HEX_32.test(record.blockHash as string) ||
    !HEX_32.test(record.chainPointId as string) ||
    !NATURAL.test(record.slot as string) ||
    !NATURAL.test(record.blockNo as string) ||
    !NATURAL.test(record.finalityDepth as string) ||
    BigInt(record.finalityDepth as string) === 0n ||
    !HEX_28.test(record.timedOutHeaderHash as string) ||
    (record.removalApproach !== "PruneUnavailableBlockDescendant" &&
      record.removalApproach !== "RemoveLastUnavailableBlock") ||
    !Array.isArray(record.consumedQueueOutRefs) ||
    record.consumedQueueOutRefs.some(
      (outRef) => !OUT_REF.test(outRef as string),
    ) ||
    continued === null ||
    continued.some(
      (entry) =>
        entry === null ||
        !(
          entry.headerHash === null || HEX_28.test(entry.headerHash as string)
        ) ||
        !OUT_REF.test(entry.consumedOutRef as string) ||
        !OUT_REF.test(entry.producedOutRef as string),
    ) ||
    !Array.isArray(record.removedHeaderHashes) ||
    record.removedHeaderHashes.some((hash) => !HEX_28.test(hash as string)) ||
    !HEX_32.test(record.transitionDigest as string)
  ) {
    return null;
  }
  const canonicalContinued = continued.map((entry) => ({
    headerHash: entry!.headerHash as string | null,
    consumedOutRef: entry!.consumedOutRef as string,
    producedOutRef: entry!.producedOutRef as string,
  }));
  const canonical = {
    schemaVersion: record.schemaVersion,
    hubOraclePolicyId: record.hubOraclePolicyId as string,
    stateQueuePolicyId: record.stateQueuePolicyId as string,
    transactionHash: record.transactionHash as string,
    blockHash: record.blockHash as string,
    slot: record.slot as string,
    blockNo: record.blockNo as string,
    chainPointId: record.chainPointId as string,
    finalityDepth: record.finalityDepth as string,
    timedOutHeaderHash: record.timedOutHeaderHash as string,
    removalApproach: record.removalApproach,
    consumedQueueOutRefs: record.consumedQueueOutRefs as string[],
    continuedQueueOutRefs: canonicalContinued,
    removedHeaderHashes: record.removedHeaderHashes as string[],
  } satisfies Omit<StateQueueCorrectionTransition, "transitionDigest">;
  return digest(withoutDigest(canonical)) === record.transitionDigest
    ? Object.freeze({
        ...canonical,
        transitionDigest: record.transitionDigest as string,
      })
    : null;
};
