import { Data } from "@lucid-evolution/lucid";

import {
  StateQueueRedeemer,
  type StateQueueRedeemer as StateQueueRedeemerType,
} from "./state-queue.js";
import { parseStateQueueCorrectionTransition } from "./state-queue-correction-transition.derive-state-queue-authenticated-transition.js";
import { correctionLockWitnessMatchesTransition } from "./state-queue-correction-transition.derive-state-queue-correction-transition.js";
import {
  isCanonicalStateQueueRedeemerCbor,
  outputReferenceLabel,
  parseStateQueueCorrectionLockWitness,
  parseStateQueueTransitionDelta,
  timeoutRemoval,
} from "./state-queue-correction-transition.parse-state-queue-correction-lock-witness.js";
import {
  digest,
  exactRecord,
  HEX_28,
  HEX_32,
  type Json,
  NATURAL,
  OUT_REF,
  stableJson,
  STATE_QUEUE_AUTHENTICATED_TRANSITION_SCHEMA_VERSION,
  type StateQueueAuthenticatedTransition,
} from "./state-queue-correction-transition.state-queue-correction-lock-witness.js";

export const parseStateQueueAuthenticatedTransition = (
  value: unknown,
): StateQueueAuthenticatedTransition | null => {
  const record = exactRecord(value, [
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
    "transitionKind",
    "stateQueueMintRedeemer",
    "queueDelta",
    "consumedQueueOutRefs",
    "continuedQueueOutRefs",
    "removedHeaderHashes",
    "correctionLockWitness",
    "correctionTransition",
    "transitionDigest",
  ]);
  const mintRedeemer = exactRecord(record?.stateQueueMintRedeemer, [
    "purpose",
    "index",
    "cborHex",
  ]);
  const continued = Array.isArray(record?.continuedQueueOutRefs)
    ? record.continuedQueueOutRefs.map((entry) =>
        exactRecord(entry, ["headerHash", "consumedOutRef", "producedOutRef"]),
      )
    : null;
  const correction =
    record?.correctionTransition === null
      ? null
      : parseStateQueueCorrectionTransition(record?.correctionTransition);
  const correctionLockWitness = parseStateQueueCorrectionLockWitness(
    record?.correctionLockWitness,
  );
  const queueDelta = parseStateQueueTransitionDelta(record?.queueDelta);
  if (
    record === null ||
    record.schemaVersion !==
      STATE_QUEUE_AUTHENTICATED_TRANSITION_SCHEMA_VERSION ||
    !HEX_28.test(record.hubOraclePolicyId as string) ||
    !HEX_28.test(record.stateQueuePolicyId as string) ||
    !HEX_32.test(record.transactionHash as string) ||
    !HEX_32.test(record.blockHash as string) ||
    !HEX_32.test(record.chainPointId as string) ||
    !NATURAL.test(record.slot as string) ||
    !NATURAL.test(record.blockNo as string) ||
    !NATURAL.test(record.transactionIndex as string) ||
    !NATURAL.test(record.finalityDepth as string) ||
    BigInt(record.finalityDepth as string) === 0n ||
    (record.transitionKind !== "timeout_correction" &&
      record.transitionKind !== "merge" &&
      record.transitionKind !== "fraud_removal") ||
    mintRedeemer === null ||
    mintRedeemer.purpose !== "mint" ||
    !NATURAL.test(mintRedeemer.index as string) ||
    typeof mintRedeemer.cborHex !== "string" ||
    !/^(?:[0-9a-f]{2})+$/u.test(mintRedeemer.cborHex) ||
    queueDelta === null ||
    !Array.isArray(record.consumedQueueOutRefs) ||
    record.consumedQueueOutRefs.some(
      (entry) => !OUT_REF.test(entry as string),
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
    correctionLockWitness === null ||
    (record.transitionKind === "timeout_correction"
      ? correction === null
      : record.correctionTransition !== null) ||
    !HEX_32.test(record.transitionDigest as string)
  ) {
    return null;
  }
  const canonical = {
    schemaVersion: record.schemaVersion,
    hubOraclePolicyId: record.hubOraclePolicyId as string,
    stateQueuePolicyId: record.stateQueuePolicyId as string,
    transactionHash: record.transactionHash as string,
    blockHash: record.blockHash as string,
    slot: record.slot as string,
    blockNo: record.blockNo as string,
    transactionIndex: record.transactionIndex as string,
    chainPointId: record.chainPointId as string,
    finalityDepth: record.finalityDepth as string,
    transitionKind: record.transitionKind,
    stateQueueMintRedeemer: {
      purpose: "mint",
      index: mintRedeemer.index as string,
      cborHex: mintRedeemer.cborHex as string,
    },
    queueDelta,
    consumedQueueOutRefs: record.consumedQueueOutRefs as string[],
    continuedQueueOutRefs: continued.map((entry) => ({
      headerHash: entry!.headerHash as string | null,
      consumedOutRef: entry!.consumedOutRef as string,
      producedOutRef: entry!.producedOutRef as string,
    })),
    removedHeaderHashes: record.removedHeaderHashes as string[],
    correctionLockWitness,
    correctionTransition: correction,
  } satisfies Omit<StateQueueAuthenticatedTransition, "transitionDigest">;
  let decoded: StateQueueRedeemerType;
  try {
    decoded = Data.from(
      canonical.stateQueueMintRedeemer.cborHex,
      StateQueueRedeemer,
    ) as StateQueueRedeemerType;
    if (
      !isCanonicalStateQueueRedeemerCbor(
        canonical.stateQueueMintRedeemer.cborHex,
        decoded,
      )
    ) {
      return null;
    }
  } catch {
    return null;
  }
  if (
    queueDelta.previousLength < queueDelta.consumedNodes.length ||
    queueDelta.consumedNodes.length < 2 ||
    (queueDelta.consumedNodes.length > 2 &&
      !(
        typeof decoded === "object" &&
        decoded !== null &&
        "MergeToConfirmedStateV1" in decoded
      )) ||
    queueDelta.producedNodes.length !== 1
  ) {
    return null;
  }
  const [anchor, removed] = queueDelta.consumedNodes;
  if (removed!.headerHash === null) return null;
  const continuedNode = queueDelta.producedNodes[0]!;
  const topologyConsumed = queueDelta.consumedNodes
    .map((node) => node.outRef)
    .sort();
  const topologyContinued = [
    {
      headerHash: anchor!.headerHash,
      consumedOutRef: anchor!.outRef,
      producedOutRef: continuedNode.outRef,
    },
  ];
  const topologyRemoved = queueDelta.consumedNodes
    .slice(1)
    .map((node) => node.headerHash!);
  const removalTopologyIsCanonical =
    continuedNode.headerHash === anchor!.headerHash &&
    continuedNode.nextHeaderHash ===
      queueDelta.consumedNodes.at(-1)!.nextHeaderHash &&
    continuedNode.outRef.startsWith(`${canonical.transactionHash}#`) &&
    stableJson(topologyConsumed) ===
      stableJson(canonical.consumedQueueOutRefs) &&
    stableJson(topologyContinued) ===
      stableJson(canonical.continuedQueueOutRefs) &&
    stableJson(topologyRemoved) === stableJson(canonical.removedHeaderHashes);

  let semanticsAreCanonical = false;
  const correctionLockSemanticsAreCanonical =
    correctionLockWitnessMatchesTransition({
      decoded,
      witness: canonical.correctionLockWitness,
      spentInputOutRefs:
        canonical.correctionLockWitness.kind === "correction_transition"
          ? [
              ...canonical.consumedQueueOutRefs,
              canonical.correctionLockWitness.consumedOutRef,
            ]
          : canonical.consumedQueueOutRefs,
      referenceInputOutRefs:
        canonical.correctionLockWitness.kind === "idle_reference"
          ? [canonical.correctionLockWitness.referenceOutRef]
          : [],
      transactionHash: canonical.transactionHash,
    });
  if (
    canonical.transitionKind === "timeout_correction" &&
    typeof decoded === "object" &&
    decoded !== null &&
    "RemoveUnavailableBlockAfterTimeout" in decoded &&
    canonical.correctionTransition !== null
  ) {
    const nested = canonical.correctionTransition;
    const timeout = timeoutRemoval(decoded);
    if (timeout === null) return null;
    const outerNestedIdentityMatches =
      nested.hubOraclePolicyId === canonical.hubOraclePolicyId &&
      nested.stateQueuePolicyId === canonical.stateQueuePolicyId &&
      nested.transactionHash === canonical.transactionHash &&
      nested.blockHash === canonical.blockHash &&
      nested.slot === canonical.slot &&
      nested.blockNo === canonical.blockNo &&
      nested.chainPointId === canonical.chainPointId &&
      nested.finalityDepth === canonical.finalityDepth &&
      stableJson(nested.consumedQueueOutRefs) ===
        stableJson(canonical.consumedQueueOutRefs) &&
      stableJson(nested.continuedQueueOutRefs) ===
        stableJson(canonical.continuedQueueOutRefs) &&
      stableJson(nested.removedHeaderHashes) ===
        stableJson(canonical.removedHeaderHashes) &&
      nested.timedOutHeaderHash === timeout.target;
    const approachMatches =
      nested.removalApproach === timeout.name &&
      outputReferenceLabel(timeout.anchor) === anchor!.outRef &&
      `${canonical.transactionHash}#${timeout.outputIndex.toString()}` ===
        continuedNode.outRef &&
      (timeout.prune
        ? anchor!.headerHash === timeout.target
        : removed!.headerHash === timeout.target &&
          removed!.nextHeaderHash === null);
    semanticsAreCanonical = outerNestedIdentityMatches && approachMatches;
  } else if (
    canonical.transitionKind === "merge" &&
    canonical.correctionTransition === null &&
    typeof decoded === "object" &&
    decoded !== null &&
    "MergeToConfirmedStateV1" in decoded
  ) {
    const merge = decoded.MergeToConfirmedStateV1;
    semanticsAreCanonical =
      anchor!.headerHash === null &&
      merge.header_input_indices.length === 2 * topologyRemoved.length &&
      new Set(Buffer.from(merge.header_input_indices, "hex")).size ===
        topologyRemoved.length &&
      merge.confirmed_state_input_index >= 0n &&
      !Buffer.from(merge.header_input_indices, "hex").some(
        (index) => BigInt(index) === merge.confirmed_state_input_index,
      ) &&
      continuedNode.outRef ===
        `${canonical.transactionHash}#${merge.confirmed_state_output_index.toString()}`;
  } else if (
    canonical.transitionKind === "fraud_removal" &&
    canonical.correctionTransition === null &&
    typeof decoded === "object" &&
    decoded !== null &&
    "RemoveFraudulentBlockHeader" in decoded
  ) {
    const removal = decoded.RemoveFraudulentBlockHeader;
    semanticsAreCanonical =
      "RemoveLastFraudulentBlock" in removal.block_removal_approach
        ? removed!.headerHash === removal.fraudulent_blocks_header_hash &&
          removed!.nextHeaderHash === null &&
          anchor!.outRef ===
            outputReferenceLabel(
              removal.block_removal_approach.RemoveLastFraudulentBlock
                .anchor_element_input_outref,
            ) &&
          continuedNode.outRef ===
            `${canonical.transactionHash}#${removal.block_removal_approach.RemoveLastFraudulentBlock.anchor_element_output_index.toString()}`
        : anchor!.headerHash === removal.fraudulent_blocks_header_hash &&
          anchor!.outRef ===
            outputReferenceLabel(
              removal.block_removal_approach.RemoveFraudulentBlocksLink
                .fraudulent_node_input_outref,
            ) &&
          continuedNode.outRef ===
            `${canonical.transactionHash}#${removal.block_removal_approach.RemoveFraudulentBlocksLink.fraudulent_node_output_index.toString()}`;
  }
  return removalTopologyIsCanonical &&
    semanticsAreCanonical &&
    correctionLockSemanticsAreCanonical &&
    digest(canonical as unknown as Json) === record.transitionDigest
    ? Object.freeze({
        ...canonical,
        transitionDigest: record.transitionDigest as string,
      })
    : null;
};
