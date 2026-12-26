import { decodeMidgardNativeByteListPreimage } from "@al-ft/midgard-core";
import { deriveMidgardForcedTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec/forced";
import { forcedVerdictSubject } from "@al-ft/midgard-sdk/fraud-proof";

import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import {
  type DetectionSubject,
  forcedTransactionSubject,
} from "../workflow/detection-subject.js";
import {
  type InputSetUniquenessClaim,
  scanInputSetUniqueness,
} from "./scan.js";
import {
  bindForcedDuplicateInput,
  type BoundDuplicateInput,
  inputSetPairItemsAreDistinct,
  inputSetPairNamesNoDuplicate,
  inputSetsAreStrictlyIncreasingAndDisjoint,
} from "./wrongful-rejection.js";

export const INPUT_SET_UNIQUENESS_WRONGFUL_REJECTION_VIOLATION_ID =
  "input-set-uniqueness-wrongful-rejection" as const;

export const INPUT_SET_UNIQUENESS_FORCED_ACCEPTANCE_VIOLATION_ID =
  "input-set-uniqueness-forced-acceptance" as const;

export type InputSetUniquenessForcedReplayDetection = DetectionSubject &
  Readonly<{
    detectionId: string;
    headerHash: string;
    violationId: typeof INPUT_SET_UNIQUENESS_WRONGFUL_REJECTION_VIOLATION_ID;
    position: bigint;
    forcedIndex: number;
    transactionId: string;
    bound: BoundDuplicateInput;
    spendInputItemCbors: readonly string[];
    referenceInputItemCbors: readonly string[];
  }>;

export type InputSetUniquenessForcedAcceptanceDetection = DetectionSubject &
  Readonly<{
    detectionId: string;
    headerHash: string;
    violationId: typeof INPUT_SET_UNIQUENESS_FORCED_ACCEPTANCE_VIOLATION_ID;
    position: bigint;
    forcedIndex: number;
    transactionId: string;
    claim: InputSetUniquenessClaim;
    nativeTxCompactCbor: string;
    spendInputItemCbors: readonly string[];
    referenceInputItemCbors: readonly string[];
  }>;

const decodeVerifiedForcedInputs = (
  transaction: CanonicalBlockEvidence["reconstruction"]["forcedTransactions"][number],
): Readonly<{
  spendInputItemCbors: readonly string[];
  referenceInputItemCbors: readonly string[];
}> => {
  const material = deriveMidgardForcedTxFaultEvidenceMaterial(
    transaction.fullTransactionCbor,
  );
  const source = transaction.value.submitted_source;
  if (
    material.transactionId.toString("hex") !== transaction.value.tx_id ||
    material.proofSource.compactCbor.toString("hex") !== source.compact_cbor ||
    material.proofSource.witnessSetCompactCbor.toString("hex") !==
      source.witness_set_compact_cbor ||
    material.proofSource.fieldPreimageLengthsCbor.toString("hex") !==
      source.field_preimage_lengths_cbor
  ) {
    throw new Error(
      "inputSetUniqueness: forced preimage differs from authenticated leaf",
    );
  }
  const items = (fieldIndex: 0 | 1): readonly string[] => {
    const field = material.fieldPreimages[fieldIndex];
    if (field === undefined) {
      throw new Error(
        `inputSetUniqueness: forced field ${fieldIndex.toString()} disappeared`,
      );
    }
    return decodeMidgardNativeByteListPreimage(
      field,
      `inputSetUniqueness forced field ${fieldIndex.toString()}`,
    ).map((item) => Buffer.from(item).toString("hex"));
  };
  return {
    spendInputItemCbors: items(0),
    referenceInputItemCbors: items(1),
  };
};

/** Complete retained-DA scan; no verdict/evidence callback crosses this API. */
export const detectInputSetUniquenessForcedReplay = (
  block: CanonicalBlockEvidence,
): readonly InputSetUniquenessForcedReplayDetection[] => {
  const detections: InputSetUniquenessForcedReplayDetection[] = [];
  block.reconstruction.forcedTransactions.forEach(
    (transaction, forcedIndex) => {
      const verdict = transaction.value.verdict;
      if (
        verdict === "ForcedTxValid" ||
        typeof verdict.ForcedTxInvalid.reason !== "object" ||
        !("DuplicateInput" in verdict.ForcedTxInvalid.reason)
      ) {
        return;
      }
      const { spendInputItemCbors, referenceInputItemCbors } =
        decodeVerifiedForcedInputs(transaction);
      const bound = bindForcedDuplicateInput(
        forcedVerdictSubject({
          transactionId: transaction.value.tx_id,
          sourceKey: transaction.key,
          rejectionReason: verdict.ForcedTxInvalid.reason,
        }),
      );
      const count = (field: bigint) =>
        field === 0n
          ? BigInt(spendInputItemCbors.length)
          : field === 1n
            ? BigInt(referenceInputItemCbors.length)
            : -1n;
      // A pair that cannot name two distinct inputs contradicts the rejection
      // via step-04 Arm 1 at cursor 0; an in-range pair whose items differ
      // contradicts it in O(1) via step-04 Arm 2 (`ItemDistinct`), even when
      // the input lists are unordered.
      const namesNoDuplicate = inputSetPairNamesNoDuplicate({
        bound,
        spendCount: BigInt(spendInputItemCbors.length),
        referenceCount: BigInt(referenceInputItemCbors.length),
      });
      const itemsAreDistinct = inputSetPairItemsAreDistinct({
        bound,
        spendInputItemCbors,
        referenceInputItemCbors,
      });
      if (
        !namesNoDuplicate &&
        !itemsAreDistinct &&
        (!inputSetsAreStrictlyIncreasingAndDisjoint({
          spendInputItemCbors,
          referenceInputItemCbors,
        }) ||
          bound.first_item_index < 0n ||
          bound.second_item_index < 0n ||
          bound.first_item_index >= count(bound.first_field_index) ||
          bound.second_item_index >= count(bound.second_field_index) ||
          bound.first_field_index > bound.second_field_index ||
          (bound.first_field_index === bound.second_field_index &&
            bound.first_item_index >= bound.second_item_index))
      ) {
        return;
      }
      detections.push(
        Object.freeze({
          ...forcedTransactionSubject(transaction.key),
          detectionId: `${INPUT_SET_UNIQUENESS_WRONGFUL_REJECTION_VIOLATION_ID}:forced:${forcedIndex.toString()}:${transaction.value.tx_id}`,
          headerHash: block.headerHash,
          violationId: INPUT_SET_UNIQUENESS_WRONGFUL_REJECTION_VIOLATION_ID,
          position: BigInt(forcedIndex),
          forcedIndex,
          transactionId: transaction.value.tx_id,
          bound,
          spendInputItemCbors: Object.freeze(spendInputItemCbors),
          referenceInputItemCbors: Object.freeze(referenceInputItemCbors),
        }),
      );
    },
  );
  return Object.freeze(detections);
};

/**
 * Retained-DA Direction-A scan for `ForcedTxValid` leaves whose spend or
 * reference inputs violate intra-transaction uniqueness/disjointness.
 * Convictable via `step_01` (`ForcedSource` -> `step_02` with `source_kind = 1`)
 * followed by `step_02`.
 */
export const detectInputSetUniquenessForcedAcceptanceReplay = (
  block: CanonicalBlockEvidence,
): readonly InputSetUniquenessForcedAcceptanceDetection[] => {
  const detections: InputSetUniquenessForcedAcceptanceDetection[] = [];
  block.reconstruction.forcedTransactions.forEach(
    (transaction, forcedIndex) => {
      if (transaction.value.verdict !== "ForcedTxValid") {
        return;
      }
      const { spendInputItemCbors, referenceInputItemCbors } =
        decodeVerifiedForcedInputs(transaction);
      const [claim] = scanInputSetUniqueness({
        spendInputItemCbors,
        referenceInputItemCbors,
      });
      if (claim === undefined) {
        return;
      }
      const claimSuffix =
        claim.kind === "spendReferenceOverlap"
          ? `${claim.kind}:${claim.spendIndex.toString()}:${claim.referenceIndex.toString()}`
          : `${claim.kind}:${claim.firstIndex.toString()}:${claim.secondIndex.toString()}`;
      detections.push(
        Object.freeze({
          ...forcedTransactionSubject(transaction.key),
          detectionId: `${INPUT_SET_UNIQUENESS_FORCED_ACCEPTANCE_VIOLATION_ID}:forced:${forcedIndex.toString()}:${transaction.value.tx_id}:${claimSuffix}`,
          headerHash: block.headerHash,
          violationId: INPUT_SET_UNIQUENESS_FORCED_ACCEPTANCE_VIOLATION_ID,
          position: BigInt(forcedIndex),
          forcedIndex,
          transactionId: transaction.value.tx_id,
          claim,
          nativeTxCompactCbor: transaction.value.submitted_source.compact_cbor,
          spendInputItemCbors: Object.freeze(spendInputItemCbors),
          referenceInputItemCbors: Object.freeze(referenceInputItemCbors),
        }),
      );
    },
  );
  return Object.freeze(detections);
};
