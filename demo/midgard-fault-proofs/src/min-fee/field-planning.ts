import {
  type FieldCarriage,
  type NativeTxWitnessSetCompact,
} from "@al-ft/midgard-sdk/core";
import { resolveCertificateReferenceIndex } from "@al-ft/midgard-sdk/state-queue";
import { type UTxO } from "@lucid-evolution/lucid";

import { fieldPublicationDatums } from "../field-opening.own-field-carriage.js";
import {
  type FaultProofFieldOpeningPlan,
  planFaultProofFieldOpening,
} from "../field-opening.plan-fault-proof-field-opening.js";
import { faultProofFieldCarriage } from "../field-opening.publish-fault-proof-field-carriage.js";

/**
 * Maximum aggregate Tier-1 inline preimage bytes carried inside a single
 * `min_fee/step_02` redeemer. When all nine fields together exceed this budget,
 * the largest inline fields are auto-promoted to Tier-2 (`RawUtxo`) so the
 * final transaction stays comfortably below Cardano's 16,384-byte limit.
 */
export const MIN_FEE_MAX_AGGREGATE_INLINE_PREIMAGE_BYTES = 6_000;

const planOneField = ({
  anchorSourceKind,
  fieldIndex,
  anchorTxId,
  anchorWitnessSetHash,
  nativeTxCompactCbor,
  witnessSet,
  itemCbors,
  owner,
  publish,
  labelPrefix,
}: {
  readonly anchorSourceKind: 0n | 1n;
  readonly fieldIndex: number;
  readonly anchorTxId: string;
  readonly anchorWitnessSetHash: string;
  readonly nativeTxCompactCbor: string;
  readonly witnessSet: NativeTxWitnessSetCompact;
  readonly itemCbors: readonly Uint8Array[];
  readonly owner: string;
  readonly publish: boolean;
  readonly labelPrefix: string;
}): FaultProofFieldOpeningPlan =>
  planFaultProofFieldOpening({
    anchorSourceKind,
    fieldIndex,
    anchorTxId,
    nativeTxCompactCbor,
    itemCbors,
    owner,
    publish,
    ...(fieldIndex < 6
      ? {}
      : {
          witnessSet,
          anchorWitnessSetHash,
        }),
    label: `${labelPrefix} field ${fieldIndex.toString()}`,
  });

/**
 * Plans all nine `min_fee/step_02` field openings deterministically,
 * auto-promoting the largest Tier-1 (`Inline`) fields to Tier-2 (`RawUtxo`)
 * whenever aggregate inline preimage bytes exceed
 * {@link MIN_FEE_MAX_AGGREGATE_INLINE_PREIMAGE_BYTES}.
 */
export const planMinFeeFieldOpenings = ({
  anchorSourceKind,
  anchorTxId,
  anchorWitnessSetHash,
  nativeTxCompactCbor,
  witnessSet,
  fieldItemCbors,
  owner,
  publishCarriages,
  labelPrefix,
}: {
  readonly anchorSourceKind: 0n | 1n;
  readonly anchorTxId: string;
  readonly anchorWitnessSetHash: string;
  readonly nativeTxCompactCbor: string;
  readonly witnessSet: NativeTxWitnessSetCompact;
  readonly fieldItemCbors: readonly (readonly Uint8Array[])[];
  readonly owner: string;
  readonly publishCarriages: boolean;
  readonly labelPrefix: string;
}): readonly FaultProofFieldOpeningPlan[] => {
  const plans = fieldItemCbors.map((itemCbors, fieldIndex) =>
    planOneField({
      anchorSourceKind,
      fieldIndex,
      anchorTxId,
      anchorWitnessSetHash,
      nativeTxCompactCbor,
      witnessSet,
      itemCbors,
      owner,
      publish: publishCarriages,
      labelPrefix,
    }),
  );
  if (publishCarriages) return Object.freeze(plans);

  let aggregateInlineBytes = 0;
  for (const planned of plans) {
    if (planned.plan.tier === "Inline") {
      aggregateInlineBytes += planned.preimage.length;
    }
  }
  if (aggregateInlineBytes <= MIN_FEE_MAX_AGGREGATE_INLINE_PREIMAGE_BYTES) {
    return Object.freeze(plans);
  }

  const inlineIndices = plans
    .map((planned, fieldIndex) => ({
      fieldIndex,
      length: planned.preimage.length,
      tier: planned.plan.tier,
    }))
    .filter(({ tier }) => tier === "Inline")
    .sort((left, right) =>
      right.length !== left.length
        ? right.length - left.length
        : left.fieldIndex - right.fieldIndex,
    );

  for (const { fieldIndex, length } of inlineIndices) {
    if (aggregateInlineBytes <= MIN_FEE_MAX_AGGREGATE_INLINE_PREIMAGE_BYTES) {
      break;
    }
    plans[fieldIndex] = planOneField({
      anchorSourceKind,
      fieldIndex,
      anchorTxId,
      anchorWitnessSetHash,
      nativeTxCompactCbor,
      witnessSet,
      itemCbors: fieldItemCbors[fieldIndex]!,
      owner,
      publish: true,
      labelPrefix,
    });
    aggregateInlineBytes -= length;
  }
  return Object.freeze(plans);
};

/**
 * Resolves one `min_fee/step_02` field carriage against the transaction's
 * reference inputs. Tier-3 (`Certified`) fields emit
 * `chunk_ref_input_indices: []` matching Plutarch `MinFee.hs`'s O(1)
 * `pcertifiedTotal` (zero chunk reference inputs required).
 */
export const minFeeFieldCarriage = ({
  planned,
  referenceInputs,
  certificatePolicyId,
  label,
}: {
  readonly planned: FaultProofFieldOpeningPlan;
  readonly referenceInputs: readonly UTxO[];
  readonly certificatePolicyId: string;
  readonly label: string;
}): FieldCarriage => {
  if (planned.plan.tier !== "Certified") {
    return faultProofFieldCarriage({
      planned,
      referenceInputs,
      certificatePolicyId,
      label,
    });
  }
  if (planned.plan.certificate === null) {
    throw new Error(`${label} tier-3 plan carries no §8.6 certificate.`);
  }
  const certRefIndex = resolveCertificateReferenceIndex({
    certificatePolicyId,
    txIdHex: planned.plan.txId.toString("hex"),
    fieldIndex: planned.plan.fieldIndex,
    fieldHashHex: planned.plan.commitment.toString("hex"),
    referenceInputs,
    label,
  });
  return {
    Certified: {
      cert_ref_input_index: BigInt(certRefIndex),
      chunk_ref_input_indices: [],
    },
  };
};

/**
 * Retains only publication UTxOs needed by Tier-2 (`RawUtxo`) fields so Tier-3
 * chunk UTxOs never enter `min_fee/step_02`'s reference inputs.
 */
export const filterMinFeeRawPublicationUtxos = (
  plans: readonly FaultProofFieldOpeningPlan[],
  publications: readonly UTxO[],
): readonly UTxO[] => {
  const requiredDatums = new Set<string>();
  for (const planned of plans) {
    if (planned.plan.tier !== "RawUtxo") continue;
    for (const datum of fieldPublicationDatums(planned.plan)) {
      requiredDatums.add(datum);
    }
  }
  if (requiredDatums.size === 0) return [];
  return publications.filter(
    (utxo) => utxo.datum != null && requiredDatums.has(utxo.datum),
  );
};
